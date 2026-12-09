"""Web fetch tool with SSRF guards.

``web_fetch`` retrieves one http(s) URL or a batch of URLs in a single call
and returns bounded plain text. Batching known URLs saves tool round trips:
results are labeled per URL, failures stay inline, and duplicates are
deduped. Fail-closed guards: http/https only, no embedded credentials, and
every resolved host address must be public (loopback, private, link-local,
reserved, multicast, and unspecified ranges are refused).

Configuration lives under ``[web]`` in config.toml; the tool is registered
only when ``[web].enabled`` is true. A fetcher/resolver may be injected for
tests; production uses :mod:`requests` and :func:`socket.getaddrinfo`.
"""

from __future__ import annotations

import ipaddress
import socket
from html.parser import HTMLParser
from typing import Any, Dict, List, Optional, Tuple, Union
from urllib.parse import urljoin, urlsplit

from langchain_core.tools import StructuredTool, tool
from pydantic import BaseModel, Field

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


def _default_fetcher(url: str, timeout: float) -> Tuple[int, str, bytes]:
    import requests

    with requests.get(
        url,
        headers={"User-Agent": USER_AGENT, "Accept": "text/*, application/json;q=0.9"},
        timeout=timeout,
        stream=True,
        allow_redirects=False,
    ) as response:
        if 300 <= response.status_code < 400:
            location = response.headers.get("Location") or ""
            raise WebRedirectError(url, urljoin(url, location))
        chunks: List[bytes] = []
        remaining = MAX_RESPONSE_BYTES
        for chunk in response.iter_content(chunk_size=65536):
            if remaining <= 0:
                break
            chunks.append(chunk[:remaining])
            remaining -= len(chunk)
        return (
            response.status_code,
            response.headers.get("Content-Type", ""),
            b"".join(chunks),
        )


def _resolve_host(host: str) -> Tuple[str, ...]:
    infos = socket.getaddrinfo(host, None)
    return tuple(sorted({str(info[4][0]) for info in infos}))


def _check_url(url: str, resolver) -> Optional[str]:
    parts = urlsplit(url)
    if parts.scheme not in ("http", "https"):
        return f"Only http and https URLs are supported, not '{parts.scheme}'."
    if "@" in parts.netloc:
        return "URLs with embedded credentials are not supported."
    host = parts.hostname
    if not host:
        return "URL has no host."
    try:
        addresses = resolver(host)
    except OSError as error:
        return f"Could not resolve host '{host}': {error}"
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
                f"host '{host}'."
            )
    return None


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

    timeout = float(settings.get("timeout_seconds", DEFAULT_TIMEOUT_SECONDS))
    default_max_chars = int(settings.get("max_chars", DEFAULT_MAX_CHARS))
    resolve = resolver or _resolve_host
    fetch = fetcher or (lambda url: _default_fetcher(url, timeout))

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
            refusal = _check_url(target, resolve)
            if refusal is not None:
                return refusal
            try:
                status, content_type, payload = fetch(target)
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
        return "\n\n".join(blocks)[:MAX_TOTAL_CHARS]

    return [web_fetch]
