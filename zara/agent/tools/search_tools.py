"""Web search tool behind a backend seam.

``web_search`` queries a configured search backend and formats bounded
results. The backend is duck-typed: any object exposing
``async def search(query: str, k: int) -> list[dict]`` where each dict carries
``title``, ``url``, and ``snippet``. The tool is registered only when a
backend is bound; production backends (for example a local SearXNG endpoint)
land with the hub wiring.
"""

from __future__ import annotations

from typing import Any, Dict, List, Optional

from langchain_core.tools import StructuredTool, tool
from pydantic import BaseModel, Field

SEARCH_TOOL_NAMES = frozenset({"web_search"})

SNIPPET_MAX_CHARS = 200
QUERY_MAX_CHARS = 2000


class WebSearchArgs(BaseModel):
    query: str = Field(..., description="Search query.")
    k: int = Field(5, ge=1, le=10, description="How many results to return.")


def _short(text: str, limit: int = SNIPPET_MAX_CHARS) -> str:
    clean = " ".join(str(text).split())
    if len(clean) <= limit:
        return clean
    return clean[: limit - 1] + "…"


def build_search_tools(search_backend=None) -> List[StructuredTool]:
    """Build the search tools for one bound search backend."""

    if search_backend is None:
        return []

    @tool("web_search", args_schema=WebSearchArgs)
    async def web_search(query: str, k: int = 5) -> str:
        """Search the web and return numbered results with title, URL, and snippet."""

        clean_query = query.strip()
        if not clean_query:
            return "Provide a search query."
        if len(clean_query) > QUERY_MAX_CHARS:
            return f"Invalid query: queries are limited to {QUERY_MAX_CHARS} characters."
        try:
            results = await search_backend.search(clean_query, int(k))
        except Exception as error:
            return f"Web search failed: {error}"
        if not results:
            return f"No results for '{clean_query}'."
        lines: List[str] = []
        for index, row in enumerate(results, start=1):
            if not isinstance(row, dict):
                continue
            lines.append(
                f"{index}. {row.get('title', '')}\n"
                f"   {row.get('url', '')}\n"
                f"   {_short(str(row.get('snippet', '')))}"
            )
        if not lines:
            return f"No results for '{clean_query}'."
        return "\n".join(lines)

    return [web_search]
