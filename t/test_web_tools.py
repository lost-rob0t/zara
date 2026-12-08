import asyncio

import pytest

from zara.agent.tools.builtin_tools import get_builtin_tools
from zara.agent.tools.web_tools import build_web_tools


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
