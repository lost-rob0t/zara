import asyncio
import http.server
import socket
import threading
from contextlib import contextmanager

import pytest

from zara.agent.tools import web_tools
from zara.agent.tools.builtin_tools import get_builtin_tools
from zara.agent.tools.web_tools import MAX_BATCH_URLS, MAX_RESPONSE_BYTES, build_web_tools

REDIRECT_SOURCE = "https://public.example/start"
REDIRECT_TARGET = "http://127.0.0.1:8080/admin"


class _FakeResponse:
    def __init__(self, status_code, headers, body=b""):
        self.status_code = status_code
        self.headers = headers
        self._body = body

    def iter_content(self, chunk_size):
        yield self._body

    def close(self):
        pass

    def __enter__(self):
        return self

    def __exit__(self, *exc_info):
        self.close()
        return False


class _FollowingRequests:
    """Emulates requests.get with the library's documented default: redirects are followed.

    Following happens inside the library, so with the default the private hop
    is fetched and its response returned without any further requests.get call;
    ``allow_redirects=False`` suppresses the hop.
    """

    def __init__(self):
        self.calls: list[str] = []

    def __call__(self, url, headers=None, timeout=None, stream=False, allow_redirects=True):
        self.calls.append(url)
        if url == REDIRECT_SOURCE and allow_redirects:
            self.calls.append(REDIRECT_TARGET)
            return _FakeResponse(200, {"Content-Type": "text/plain"}, b"secret admin page")
        if url == REDIRECT_SOURCE:
            return _FakeResponse(302, {"Location": REDIRECT_TARGET})
        return _FakeResponse(200, {"Content-Type": "text/plain"}, b"secret admin page")


def fake_fetcher(url):
    return 200, "text/plain", f"body of {url}".encode()


def public_resolver(host):
    return ("8.8.8.8",)


@pytest.fixture
def tools():
    return build_web_tools(
        {"enabled": True}, fetcher=fake_fetcher, resolver=public_resolver
    )


def by_name(tools, name):
    return {tool.name: tool for tool in tools}[name]


def test_web_tools_omitted_without_config():
    assert build_web_tools() == []
    assert build_web_tools({}) == []
    assert build_web_tools({"enabled": False}) == []


def test_web_fetch_registered_when_enabled():
    tools = build_web_tools({"enabled": True}, fetcher=fake_fetcher)
    names = {tool.name for tool in tools}
    assert "web_fetch" in names


def test_web_fetch_registered_via_get_builtin_tools():
    tools = get_builtin_tools(web_config={"enabled": True})
    tools = [tool for tool in tools if tool.name == "web_fetch"]
    assert len(tools) == 1


def test_web_fetch_returns_bounded_text(tools):
    result = asyncio.run(by_name(tools, "web_fetch").ainvoke({"url": "https://zara.local/page"}))
    assert result == "body of https://zara.local/page"


def test_web_fetch_bounds_output(tools):
    big = "x" * 5000

    def big_fetcher(url):
        return 200, "text/plain", big.encode()

    bounded = build_web_tools(
        {"enabled": True}, fetcher=big_fetcher, resolver=public_resolver
    )
    result = asyncio.run(
        by_name(bounded, "web_fetch").ainvoke({"url": "https://zara.local/big", "max_chars": 200})
    )
    assert len(result) == 200


def test_web_fetch_strips_html():
    html = (
        "<html><head><style>body{color:red}</style></head>"
        "<body><h1>Title</h1><script>evil()</script>"
        "<p>Hello   world</p></body></html>"
    )

    def html_fetcher(url):
        return 200, "text/html; charset=utf-8", html.encode()

    tools = build_web_tools(
        {"enabled": True}, fetcher=html_fetcher, resolver=public_resolver
    )
    result = asyncio.run(by_name(tools, "web_fetch").ainvoke({"url": "https://zara.local/"}))
    assert result == "Title Hello world"


def test_web_fetch_refuses_non_http_scheme(tools):
    result = asyncio.run(by_name(tools, "web_fetch").ainvoke({"url": "ftp://zara.local/file"}))
    assert "http" in result.lower()
    assert "ftp" in result.lower()


def test_web_fetch_refuses_embedded_credentials(tools):
    result = asyncio.run(
        by_name(tools, "web_fetch").ainvoke({"url": "https://user:pass@zara.local/"})
    )
    assert "credential" in result.lower()


def test_web_fetch_refuses_loopback():
    tools = build_web_tools({"enabled": True}, fetcher=fake_fetcher)
    result = asyncio.run(by_name(tools, "web_fetch").ainvoke({"url": "http://127.0.0.1:8080/"}))
    assert "non-public" in result.lower()


def test_web_fetch_refuses_localhost():
    tools = build_web_tools({"enabled": True}, fetcher=fake_fetcher)
    result = asyncio.run(by_name(tools, "web_fetch").ainvoke({"url": "http://localhost/"}))
    assert "non-public" in result.lower()


def test_web_fetch_reports_http_error(tools):
    def failing_fetcher(url):
        return 404, "text/plain", b"missing"

    tools = build_web_tools(
        {"enabled": True}, fetcher=failing_fetcher, resolver=public_resolver
    )
    result = asyncio.run(by_name(tools, "web_fetch").ainvoke({"url": "https://zara.local/missing"}))
    assert "404" in result


def test_web_fetch_maps_fetch_errors(tools):
    def raising_fetcher(url):
        raise OSError("connection refused")

    tools = build_web_tools(
        {"enabled": True}, fetcher=raising_fetcher, resolver=public_resolver
    )
    result = asyncio.run(by_name(tools, "web_fetch").ainvoke({"url": "https://zara.local/"}))
    assert "web fetch failed" in result.lower()
    assert "connection refused" in result.lower()


def test_web_fetch_empty_body(tools):
    tools = build_web_tools(
        {"enabled": True},
        fetcher=lambda url: (200, "text/plain", b""),
        resolver=public_resolver,
    )
    result = asyncio.run(by_name(tools, "web_fetch").ainvoke({"url": "https://zara.local/empty"}))
    assert "no content" in result.lower()


def test_web_fetch_batch_returns_labeled_blocks():
    def multi_fetcher(url):
        return 200, "text/plain", f"body of {url}".encode()

    tools = build_web_tools(
        {"enabled": True}, fetcher=multi_fetcher, resolver=public_resolver
    )
    result = asyncio.run(
        by_name(tools, "web_fetch").ainvoke(
            {"url": ["https://a.local/x", "https://b.local/y"]}
        )
    )
    assert "== https://a.local/x ==" in result
    assert "== https://b.local/y ==" in result
    assert "body of https://a.local/x" in result
    assert "body of https://b.local/y" in result


def test_web_fetch_batch_reports_failures_inline():
    def mixed_fetcher(url):
        if "missing" in url:
            return 404, "text/plain", b"gone"
        return 200, "text/plain", f"body of {url}".encode()

    tools = build_web_tools(
        {"enabled": True}, fetcher=mixed_fetcher, resolver=public_resolver
    )
    result = asyncio.run(
        by_name(tools, "web_fetch").ainvoke(
            {"url": ["https://a.local/missing", "https://b.local/ok"]}
        )
    )
    assert "404" in result
    assert "body of https://b.local/ok" in result


def test_web_fetch_batch_dedupes_urls():
    calls: list[str] = []

    def counting_fetcher(url):
        calls.append(url)
        return 200, "text/plain", f"body of {url}".encode()

    tools = build_web_tools(
        {"enabled": True}, fetcher=counting_fetcher, resolver=public_resolver
    )
    result = asyncio.run(
        by_name(tools, "web_fetch").ainvoke(
            {"url": ["https://a.local/x", "https://a.local/x", "https://b.local/y"]}
        )
    )
    assert calls == ["https://a.local/x", "https://b.local/y"]
    assert result.count("== https://a.local/x ==") == 1
    assert result.count("== https://b.local/y ==") == 1


def test_web_fetch_batch_rejects_oversized_batch():
    tools = build_web_tools({"enabled": True}, fetcher=fake_fetcher, resolver=public_resolver)
    urls = [f"https://n{i}.local/" for i in range(MAX_BATCH_URLS + 1)]
    result = asyncio.run(by_name(tools, "web_fetch").ainvoke({"url": urls}))
    assert "batch limit" in result.lower()


def test_web_fetch_batch_rejects_empty_list():
    tools = build_web_tools({"enabled": True}, fetcher=fake_fetcher, resolver=public_resolver)
    result = asyncio.run(by_name(tools, "web_fetch").ainvoke({"url": []}))
    assert "at least one url" in result.lower()


def test_web_fetch_tool_instructions_recommend_batching(tools):
    description = by_name(tools, "web_fetch").description.lower()
    assert "batch" in description


def test_web_fetch_refuses_redirect_to_private_target(monkeypatch):
    fake = _FollowingRequests()
    monkeypatch.setattr("requests.get", fake)
    tools = build_web_tools({"enabled": True}, resolver=public_resolver)
    result = asyncio.run(
        by_name(tools, "web_fetch").ainvoke({"url": REDIRECT_SOURCE})
    )
    assert all("127.0.0.1" not in call for call in fake.calls)
    assert "redirect" in result.lower()
    assert "127.0.0.1:8080" in result


def test_web_fetch_surfaces_redirect_target_inline():
    def redirecting_fetcher(url):
        raise web_tools.WebRedirectError(url, REDIRECT_TARGET)

    tools = build_web_tools(
        {"enabled": True}, fetcher=redirecting_fetcher, resolver=public_resolver
    )
    result = asyncio.run(
        by_name(tools, "web_fetch").ainvoke({"url": REDIRECT_SOURCE})
    )
    assert f"redirected to {REDIRECT_TARGET}" in result
    assert "blocked by ssrf guard" in result.lower()
