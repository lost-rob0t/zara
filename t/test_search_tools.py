import asyncio

import pytest

from zara.agent.tools.builtin_tools import get_builtin_tools
from zara.agent.tools.search_tools import build_search_tools


class FakeBackend:
    def __init__(self, results=None, error=None) -> None:
        self.results = results if results is not None else [
            {
                "title": "Zara docs",
                "url": "https://docs.zara.local/tools",
                "snippet": "Tool domains for chat, web, and search.",
            }
        ]
        self.error = error
        self.queries: list[tuple[str, int]] = []

    async def search(self, query, k):
        if self.error is not None:
            raise self.error
        self.queries.append((query, k))
        return self.results[:k]


@pytest.fixture
def tools():
    return build_search_tools(FakeBackend())


def by_name(tools, name):
    return {tool.name: tool for tool in tools}[name]


def test_search_tools_omitted_without_backend():
    assert build_search_tools(None) == []


def test_web_search_registered_with_backend():
    tools = build_search_tools(FakeBackend())
    names = {tool.name for tool in tools}
    assert "web_search" in names


def test_web_search_not_registered_via_get_builtin_tools():
    tools = get_builtin_tools()
    names = {tool.name for tool in tools}
    assert "web_search" not in names


def test_web_search_formats_results(tools):
    result = asyncio.run(by_name(tools, "web_search").ainvoke({"query": "zara tools", "k": 5}))
    assert "1." in result
    assert "Zara docs" in result
    assert "https://docs.zara.local/tools" in result
    assert "Tool domains" in result


def test_web_search_passes_query_and_limit(tools):
    backend = FakeBackend()
    tools = build_search_tools(backend)
    asyncio.run(by_name(tools, "web_search").ainvoke({"query": "dots", "k": 3}))
    assert backend.queries == [("dots", 3)]


def test_web_search_no_results():
    tools = build_search_tools(FakeBackend(results=[]))
    result = asyncio.run(by_name(tools, "web_search").ainvoke({"query": "nothing"}))
    assert "no results" in result.lower()


def test_web_search_maps_backend_error():
    tools = build_search_tools(FakeBackend(error=RuntimeError("backend offline")))
    result = asyncio.run(by_name(tools, "web_search").ainvoke({"query": "zara"}))
    assert "web search failed" in result.lower()
    assert "backend offline" in result.lower()


def test_web_search_rejects_blank_query(tools):
    result = asyncio.run(by_name(tools, "web_search").ainvoke({"query": "   "}))
    assert "query" in result.lower()


def test_web_search_bounds_snippets(tools):
    backend = FakeBackend(
        results=[
            {
                "title": "long",
                "url": "https://docs.zara.local/long",
                "snippet": "y" * 500,
            }
        ]
    )
    tools = build_search_tools(backend)
    result = asyncio.run(by_name(tools, "web_search").ainvoke({"query": "long"}))
    assert len(result) < 500
