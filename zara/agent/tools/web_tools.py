"""Web fetch tool with SSRF guards.

``web_fetch`` retrieves one http(s) URL or a batch of URLs in a single call
and returns bounded plain text. Batching known URLs saves tool round trips:
results are labeled per URL, failures stay inline, and duplicates are
deduped. Fail-closed guards: http/https only, no embedded credentials, and
every resolved host address must be public (loopback, private, link-local,
reserved, multicast, and unspecified ranges are refused).

The fetch is pinned to the validated address: the guard resolves the host
once, and the default fetcher connects to that literal address with the
hostname kept in the Host header and — for https — in TLS SNI and
certificate verification. The fetcher performs no DNS resolution of its
own, so a check-then-fetch DNS rebinding cannot swap the target address
after validation. Redirects are never followed: they would each need their
own validation, so they are surfaced as text instead. No proxies are
honored; the connection is direct to the validated address.

Configuration lives under ``[web]`` in config.toml; the tool is registered
only when ``[web].enabled`` is true. A fetcher/resolver may be injected for
tests; production uses :mod:`http.client` and :func:`socket.getaddrinfo`.
A fetcher takes ``(url, address)`` — the target URL and the validated
address to connect to — and returns ``(status, content_type, payload)``,
or raises :class:`WebRedirectError` for a redirect hop.
"""

from __future__ import annotations

import http.client
import ipaddress
import logging
import math
import socket
from html.parser import HTMLParser
from typing import Any, Dict, List, Optional, Tuple, Union
from urllib.parse import urljoin, urlsplit

from langchain_core.tools import StructuredTool, tool
from pydantic import BaseModel, Field

logger = logging.getLogger(__name__)

WEB_TOOL_NAMES = frozenset({"web_fetch"})

DEFAULT_MAX_CHARS = 4000
DEFAULT_TIMEOUT_SECONDS = 10.0
MAX_RESPONSE_BYTES = 2_000_000
MAX_BATCH_URLS = 8
MAX_TOTAL_CHARS = 20000
USER_AGENT = "Zarathushtra/1.0 (web_fetch)"

Fetcher = Any
HostResolver = Any


class WebRedirectError(Exception):
    """A fetch target answered with a redirect hop that was not followed.

    Redirects are never followed automatically: every hop would need its own
    SSRF validation, so the redirect is surfaced as text and fetching the
    target is an explicit, fully re-validated web_fetch call.
    """

    def __init__(self, url: str, location: str) -> None:
        super().__init__(f"{url} redirected to {location or '(no Location header)'}")
        self.url = url
        self.location = location


class WebFetchArgs(BaseModel):
    url: Union[str, List[str]] = Field(
        ...,
        description=(
            "One http(s) URL, or a list of URLs to fetch in one batched call."
        ),
    )
    max_chars: int = Field(
        DEFAULT_MAX_CHARS,
        ge=200,
        le=20000,
        description="Maximum characters of text to return per URL.",
    )


class _PinnedHTTPSConnection(http.client.HTTPSConnection):
    """HTTPS connection pinned to a validated address.

    The TCP destination is the SSRF-checked address; TLS identity (SNI and
    certificate hostname verification) stays on the URL's hostname, so the
    address check cannot be dodged with short-TTL DNS and the connection
    still proves the server owns the requested hostname.
    """

    def __init__(self, address: str, server_hostname: str, **kwargs: Any) -> None:
        super().__init__(address, **kwargs)
        self._server_hostname = server_hostname

    def connect(self) -> None:
        self.sock = socket.create_connection((self.host, self.port), self.timeout)
        self.sock = self._context.wrap_socket(
            self.sock, server_hostname=self._server_hostname
        )


def _default_fetcher(url: str, timeout: float, address: str) -> Tuple[int, str, bytes]:
    parts = urlsplit(url)
    port = parts.port if parts.port is not None else (443 if parts.scheme == "https" else 80)
    path = parts.path or "/"
    if parts.query:
        path = f"{path}?{parts.query}"
    headers = {
        "Host": parts.hostname,
        "User-Agent": USER_AGENT,
        "Accept": "text/*, application/json;q=0.9",
        "Connection": "close",
    }
    if parts.scheme == "https":
        connection: http.client.HTTPConnection = _PinnedHTTPSConnection(
            address, server_hostname=parts.hostname, port=port, timeout=timeout
        )
    else:
        connection = http.client.HTTPConnection(address, port, timeout=timeout)
    try:
        connection.request("GET", path, headers=headers)
        response = connection.getresponse()
        status = response.status
        content_type = response.getheader("Content-Type") or ""
        if 300 <= status < 400:
            location = response.getheader("Location") or ""
            raise WebRedirectError(url, urljoin(url, location))
        payload = response.read(MAX_RESPONSE_BYTES + 1)
    finally:
        connection.close()
    if len(payload) > MAX_RESPONSE_BYTES:
        payload = payload[:MAX_RESPONSE_BYTES]
    return status, content_type, payload


def _resolve_host(host: str) -> Tuple[str, ...]:
    infos = socket.getaddrinfo(host, None)
    return tuple(sorted({str(info[4][0]) for info in infos}))


def _resolve_and_check(url: str, resolver) -> Tuple[Optional[str], Tuple[str, ...]]:
    parts = urlsplit(url)
    if parts.scheme not in ("http", "https"):
        return f"Only http and https URLs are supported, not '{parts.scheme}'.", ()
    if "@" in parts.netloc:
        return "URLs with embedded credentials are not supported.", ()
    host = parts.hostname
    if not host:
        return "URL has no host.", ()
    try:
        addresses = resolver(host)
    except OSError as error:
        return f"Could not resolve host '{host}': {error}", ()
    for address in addresses:
        try:
            parsed = ipaddress.ip_address(address)
        except ValueError:
            continue
        if (
            parsed.is_private
            or parsed.is_loopback
            or parsed.is_link_local
            or parsed.is_reserved
            or parsed.is_multicast
            or parsed.is_unspecified
        ):
            return (
                f"Refusing to fetch non-public address '{address}' for "
                f"host '{host}'.",
                (),
            )
    return None, tuple(addresses)


class _TextExtractor(HTMLParser):
    _SKIP = {"script", "style"}
    _BLOCK = {
        "address", "article", "aside", "blockquote", "br", "div", "dd", "dl",
        "dt", "fieldset", "figcaption", "figure", "footer", "form", "h1", "h2",
        "h3", "h4", "h5", "h6", "header", "hr", "li", "main", "nav", "ol", "p",
        "pre", "section", "table", "td", "th", "tr", "ul",
    }

    def __init__(self) -> None:
        super().__init__(convert_charrefs=True)
        self._parts: List[str] = []
        self._skip_depth = 0

    def handle_starttag(self, tag, attrs):
        if tag in self._SKIP:
            self._skip_depth += 1
        elif tag in self._BLOCK:
            self._parts.append(" ")

    def handle_endtag(self, tag):
        if tag in self._SKIP and self._skip_depth > 0:
            self._skip_depth -= 1
        elif tag in self._BLOCK:
            self._parts.append(" ")

    def handle_data(self, data):
        if self._skip_depth == 0 and data.strip():
            self._parts.append(data.strip())

    def text(self) -> str:
        return " ".join(" ".join(self._parts).split())


def _html_to_text(html: str) -> str:
    extractor = _TextExtractor()
    extractor.feed(html)
    extractor.close()
    return extractor.text()


def _decode(payload: bytes, content_type: str) -> str:
    charset = "utf-8"
    for part in content_type.split(";"):
        part = part.strip().lower()
        if part.startswith("charset="):
            charset = part.split("=", 1)[1].strip("'\" ") or "utf-8"
    try:
        return payload.decode(charset, errors="replace")
    except LookupError:
        return payload.decode("utf-8", errors="replace")


def build_web_tools(
    config: Optional[Dict[str, Any]] = None,
    fetcher: Optional[Fetcher] = None,
    resolver: Optional[HostResolver] = None,
) -> List[StructuredTool]:
    """Build the web tools; empty unless ``[web].enabled`` is true."""

    settings = dict(config or {})
    if not settings.get("enabled"):
        return []

    try:
        timeout = float(settings.get("timeout_seconds", DEFAULT_TIMEOUT_SECONDS))
        default_max_chars = int(settings.get("max_chars", DEFAULT_MAX_CHARS))
    except (TypeError, ValueError):
        logger.warning(
            "Web tools disabled: malformed [web] config: timeout_seconds and "
            "max_chars must be numbers, got %r",
            settings,
        )
        return []
    if not math.isfinite(timeout) or timeout <= 0:
        logger.warning(
            "Web tools disabled: [web] timeout_seconds must be a positive "
            "finite number, got %r",
            settings.get("timeout_seconds"),
        )
        return []
    resolve = resolver or _resolve_host
    fetch = fetcher or (lambda url, address: _default_fetcher(url, timeout, address))

    @tool("web_fetch", args_schema=WebFetchArgs)
    def web_fetch(url: Union[str, List[str]], max_chars: int = default_max_chars) -> str:
        """Fetch one or more public http(s) URLs and return bounded plain text.

        Batch known URLs together in one call (a list of URLs) instead of
        calling web_fetch repeatedly: each result is labeled with its URL and
        one bad URL never fails the rest of the batch, saving tool round
        trips. The batch limit is 8 URLs per call.
        """

        if isinstance(url, str):
            candidates = [url]
        elif isinstance(url, (list, tuple)):
            candidates = [item for item in url if isinstance(item, str)]
        else:
            return "Provide one http(s) URL or a list of URLs."

        cleaned: List[str] = []
        for candidate in candidates:
            stripped = candidate.strip()
            if stripped and stripped not in cleaned:
                cleaned.append(stripped)
        if not cleaned:
            return "Provide at least one URL."
        if len(cleaned) > MAX_BATCH_URLS:
            return (
                f"Batch limit is {MAX_BATCH_URLS} URLs per call; fetch the "
                "remaining URLs in another call."
            )

        def fetch_one(target: str) -> str:
            refusal, addresses = _resolve_and_check(target, resolve)
            if refusal is not None:
                return refusal
            if not addresses:
                host = urlsplit(target).hostname
                return f"Host '{host}' resolved to no usable address."
            try:
                status, content_type, payload = fetch(target, addresses[0])
            except WebRedirectError as redirect:
                location = redirect.location or "(no Location header)"
                return f"[redirected to {location}; blocked by SSRF guard]"
            except Exception as error:
                return f"Web fetch failed: {error}"
            if status >= 400:
                return f"Fetch failed with HTTP {status}."
            if not payload:
                return "(no content)"
            text = _decode(payload, content_type)
            if "html" in content_type.lower():
                text = _html_to_text(text)
            text = " ".join(text.split())
            if not text:
                return "(no content)"
            return text[: max(int(max_chars), 0)]

        if len(cleaned) == 1:
            return fetch_one(cleaned[0])

        blocks = [f"== {target} ==\n{fetch_one(target)}" for target in cleaned]
        combined = "\n\n".join(blocks)
        if len(combined) > MAX_TOTAL_CHARS:
            combined = (
                combined[:MAX_TOTAL_CHARS]
                + "\n\n[truncated: batch results exceed the 20000-character "
                "limit; fetch the remaining URLs individually]"
            )
        return combined

    return [web_fetch]
