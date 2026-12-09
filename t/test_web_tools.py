import asyncio
import http.server
import socket
import threading
from contextlib import contextmanager

import pytest

from zara.agent.tools import web_tools
from zara.agent.tools.builtin_tools import get_builtin_tools
from zara.agent.tools.web_tools import MAX_BATCH_URLS, MAX_RESPONSE_BYTES, build_web_tools

REDIRECT_TARGET = "http://127.0.0.1:8080/admin"
PUBLIC_PIN = "8.8.8.8"


class _StubHandler(http.server.BaseHTTPRequestHandler):
    def log_message(self, *args):
        pass

    def do_GET(self):
        body = self.server.stub_body
        if callable(body):
            body = body(self)
        self.send_response(200)
        self.send_header("Content-Type", self.server.stub_content_type)
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)


class _RedirectingHandler(http.server.BaseHTTPRequestHandler):
    def log_message(self, *args):
        pass

    def do_GET(self):
        self.send_response(302)
        self.send_header("Location", f"http://127.0.0.1:{self.server.private_port}/admin")
        self.send_header("Content-Length", "0")
        self.end_headers()


@contextmanager
def _local_server(body, content_type="text/plain", handler=_StubHandler):
    server = http.server.ThreadingHTTPServer(("127.0.0.1", 0), handler)
    server.stub_body = body
    server.stub_content_type = content_type
    thread = threading.Thread(target=server.serve_forever, daemon=True)
    thread.start()
    try:
        yield server
    finally:
        server.shutdown()
        server.server_close()
        thread.join(timeout=5)


@contextmanager
def _dns_pinned_to_server(monkeypatch, host, server, public_ip=PUBLIC_PIN):
    """Make `host` resolve to `public_ip` while connects to `public_ip` land on `server`."""
    real_getaddrinfo = socket.getaddrinfo
    real_create_connection = socket.create_connection

    def pinned_getaddrinfo(candidate, port=None, *args, **kwargs):
        if candidate == host:
            return [
                (
                    socket.AF_INET,
                    socket.SOCK_STREAM,
                    6,
                    "",
                    (public_ip, port if port else 0),
                )
            ]
        return real_getaddrinfo(candidate, port, *args, **kwargs)

    def rerouting_create_connection(address, *args, **kwargs):
        if address[0] == public_ip:
            address = ("127.0.0.1", server.server_address[1])
        return real_create_connection(address, *args, **kwargs)

    monkeypatch.setattr(socket, "getaddrinfo", pinned_getaddrinfo)
    monkeypatch.setattr(socket, "create_connection", rerouting_create_connection)
    yield


REDIRECT_TARGET = "http://127.0.0.1:8080/admin"
PUBLIC_PIN = "8.8.8.8"


def fake_fetcher(url, address=None):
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

    def big_fetcher(url, address=None):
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

    def html_fetcher(url, address=None):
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
    def failing_fetcher(url, address=None):
        return 404, "text/plain", b"missing"

    tools = build_web_tools(
        {"enabled": True}, fetcher=failing_fetcher, resolver=public_resolver
    )
    result = asyncio.run(by_name(tools, "web_fetch").ainvoke({"url": "https://zara.local/missing"}))
    assert "404" in result


def test_web_fetch_maps_fetch_errors(tools):
    def raising_fetcher(url, address=None):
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
        fetcher=lambda url, address=None: (200, "text/plain", b""),
        resolver=public_resolver,
    )
    result = asyncio.run(by_name(tools, "web_fetch").ainvoke({"url": "https://zara.local/empty"}))
    assert "no content" in result.lower()


def test_web_fetch_batch_returns_labeled_blocks():
    def multi_fetcher(url, address=None):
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
    def mixed_fetcher(url, address=None):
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

    def counting_fetcher(url, address=None):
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
    private_hits: list[str] = []

    class _CountingPrivateHandler(_StubHandler):
        def do_GET(self):
            private_hits.append(self.path)
            super().do_GET()

    with _local_server(b"private admin page") as target, _local_server(
        b"redirecting", handler=_RedirectingHandler
    ) as redirector:
        redirector.private_port = target.server_address[1]
        with _dns_pinned_to_server(monkeypatch, "redirector.example", redirector):
            tools = build_web_tools({"enabled": True})
            result = asyncio.run(
                by_name(tools, "web_fetch").ainvoke(
                    {"url": f"http://redirector.example:{redirector.server_address[1]}/start"}
                )
            )
    assert private_hits == []
    assert f"redirected to http://127.0.0.1:{target.server_address[1]}/admin" in result
    assert "blocked by ssrf guard" in result.lower()


def test_web_fetch_surfaces_redirect_target_inline():
    def redirecting_fetcher(url, address=None):
        raise web_tools.WebRedirectError(url, REDIRECT_TARGET)

    tools = build_web_tools(
        {"enabled": True}, fetcher=redirecting_fetcher, resolver=public_resolver
    )
    result = asyncio.run(
        by_name(tools, "web_fetch").ainvoke({"url": "https://public.example/start"})
    )
    assert f"redirected to {REDIRECT_TARGET}" in result
    assert "blocked by ssrf guard" in result.lower()


def test_web_fetch_pins_resolved_address_against_dns_rebinding(monkeypatch):
    with _local_server(b"victim content") as victim, _local_server(
        b"ATTACKER-CONTENT-SERVED"
    ) as attacker:
        real_getaddrinfo = socket.getaddrinfo
        real_create_connection = socket.create_connection
        resolutions: list[str] = []

        def rebinding_getaddrinfo(host, port=None, *args, **kwargs):
            if host == "rebind.example":
                resolutions.append(host)
                if len(resolutions) == 1:
                    return [
                        (
                            socket.AF_INET,
                            socket.SOCK_STREAM,
                            6,
                            "",
                            (PUBLIC_PIN, port if port else 0),
                        )
                    ]
                return [
                    (
                        socket.AF_INET,
                        socket.SOCK_STREAM,
                        6,
                        "",
                        ("127.0.0.1", attacker.server_address[1]),
                    )
                ]
            return real_getaddrinfo(host, port, *args, **kwargs)

        def rerouting_create_connection(address, *args, **kwargs):
            if address[0] == PUBLIC_PIN:
                address = ("127.0.0.1", victim.server_address[1])
            return real_create_connection(address, *args, **kwargs)

        monkeypatch.setattr(socket, "getaddrinfo", rebinding_getaddrinfo)
        monkeypatch.setattr(socket, "create_connection", rerouting_create_connection)

        tools = build_web_tools({"enabled": True})
        result = asyncio.run(
            by_name(tools, "web_fetch").ainvoke(
                {"url": f"http://rebind.example:{victim.server_address[1]}/"}
            )
        )
        assert resolutions == ["rebind.example"]
        assert "ATTACKER-CONTENT-SERVED" not in result
        assert "victim content" in result


def test_default_fetcher_connects_to_validated_address_without_dns(monkeypatch):
    destinations: list = []
    resolutions: list[str] = []
    real_create_connection = socket.create_connection
    real_getaddrinfo = socket.getaddrinfo

    def recording_create_connection(address, *args, **kwargs):
        destinations.append(tuple(address))
        raise OSError("stop before any protocol exchange")

    def recording_getaddrinfo(host, *args, **kwargs):
        resolutions.append(host)
        return real_getaddrinfo(host, *args, **kwargs)

    monkeypatch.setattr(socket, "create_connection", recording_create_connection)
    monkeypatch.setattr(socket, "getaddrinfo", recording_getaddrinfo)
    with pytest.raises(OSError):
        web_tools._default_fetcher("http://rebind.example/", 1.0, "8.8.8.8")
    assert destinations == [("8.8.8.8", 80)]
    assert resolutions == []


def test_default_fetcher_sends_hostname_host_header():
    seen_host: list[str] = []

    def recording_body(handler):
        seen_host.append(handler.headers.get("Host"))
        return b"hosted content"

    with _local_server(recording_body) as server:
        status, content_type, payload = web_tools._default_fetcher(
            f"http://myhost.example:{server.server_address[1]}/",
            1.0,
            "127.0.0.1",
        )
    assert status == 200
    assert payload == b"hosted content"
    assert seen_host == ["myhost.example"]


def test_pinned_https_connection_keeps_tls_identity_on_hostname(monkeypatch):
    recorded: dict = {}
    real_create_connection = socket.create_connection

    def recording_create_connection(address, *args, **kwargs):
        recorded["destination"] = tuple(address)
        return real_create_connection(address, *args, **kwargs)

    class _RecordingContext:
        def wrap_socket(self, sock, server_hostname=None):
            recorded["server_hostname"] = server_hostname
            raise OSError("stop before the TLS handshake")

    monkeypatch.setattr(socket, "create_connection", recording_create_connection)
    connection = web_tools._PinnedHTTPSConnection(
        "8.8.8.8", server_hostname="rebind.example", port=443
    )
    connection._context = _RecordingContext()
    with pytest.raises(OSError):
        connection.connect()
    assert recorded["destination"] == ("8.8.8.8", 443)
    assert recorded["server_hostname"] == "rebind.example"


def test_default_fetcher_caps_response_at_max_response_bytes():
    oversized = b"x" * (MAX_RESPONSE_BYTES + 500_000)
    with _local_server(oversized) as server:
        _status, _content_type, payload = web_tools._default_fetcher(
            f"http://big.example:{server.server_address[1]}/",
            5.0,
            "127.0.0.1",
        )
    assert len(payload) == MAX_RESPONSE_BYTES


def test_malformed_web_config_disables_tools_with_warning(caplog):
    import logging

    with caplog.at_level(logging.WARNING, logger="zara.agent.tools.web_tools"):
        tools = build_web_tools({"enabled": True, "timeout_seconds": "soon"})
    assert tools == []
    assert any("web tools" in record.getMessage().lower() for record in caplog.records)


def test_negative_web_timeout_disables_tools_with_warning(caplog):
    import logging

    with caplog.at_level(logging.WARNING, logger="zara.agent.tools.web_tools"):
        tools = build_web_tools({"enabled": True, "timeout_seconds": -1})
    assert tools == []
    assert any("web tools" in record.getMessage().lower() for record in caplog.records)


def test_web_tools_load_via_get_builtin_tools_with_malformed_config():
    tools = get_builtin_tools(web_config={"enabled": True, "timeout_seconds": object()})
    assert "web_fetch" not in {tool.name for tool in tools}


def test_batch_truncation_is_marked(caplog):
    long_body = ("word " * 6000).encode()

    def long_fetcher(url, address=None):
        return 200, "text/plain", long_body

    tools = build_web_tools(
        {"enabled": True}, fetcher=long_fetcher, resolver=public_resolver
    )
    result = asyncio.run(
        by_name(tools, "web_fetch").ainvoke(
            {
                "url": ["https://a.local/x", "https://b.local/y"],
                "max_chars": 20000,
            }
        )
    )
    assert "truncated" in result.lower()
    assert "a.local" in result


def test_batch_within_limit_has_no_truncation_marker():
    def small_fetcher(url, address=None):
        return 200, "text/plain", f"body of {url}".encode()

    tools = build_web_tools(
        {"enabled": True}, fetcher=small_fetcher, resolver=public_resolver
    )
    result = asyncio.run(
        by_name(tools, "web_fetch").ainvoke(
            {"url": ["https://a.local/x", "https://b.local/y"]}
        )
    )
    assert "truncated" not in result.lower()


def test_timeout_config_passes_through_to_fetcher(monkeypatch):
    recorded: dict = {}

    def recording_default_fetcher(url, timeout, address):
        recorded["url"] = url
        recorded["timeout"] = timeout
        recorded["address"] = address
        return 200, "text/plain", b"proxied body"

    monkeypatch.setattr(web_tools, "_default_fetcher", recording_default_fetcher)
    tools = build_web_tools({"enabled": True, "timeout_seconds": 1.25}, resolver=public_resolver)
    result = asyncio.run(
        by_name(tools, "web_fetch").ainvoke({"url": "https://zara.local/page"})
    )
    assert result == "proxied body"
    assert recorded == {
        "url": "https://zara.local/page",
        "timeout": 1.25,
        "address": "8.8.8.8",
    }


def test_web_fetch_call_cancels_while_fetch_in_flight():
    import threading as threading_module

    release = threading_module.Event()

    def blocking_fetcher(url, address=None):
        release.wait(timeout=10)
        return 200, "text/plain", b"late body"

    tools = build_web_tools(
        {"enabled": True}, fetcher=blocking_fetcher, resolver=public_resolver
    )

    async def scenario():
        task = asyncio.create_task(
            by_name(tools, "web_fetch").ainvoke({"url": "https://zara.local/slow"})
        )
        await asyncio.sleep(0.3)
        assert not task.done()
        task.cancel()
        with pytest.raises(asyncio.CancelledError):
            await task

    try:
        asyncio.run(scenario())
    finally:
        release.set()
