"""Memory tools bound to a memory manager.

Builders return ``None`` when no memory manager is bound, so the composition
root omits the tools instead of registering dead surfaces.
"""

import inspect
from typing import List, Literal, Optional

from langchain_core.tools import StructuredTool, tool
from pydantic import BaseModel, Field

from zara.memory import memory_entry_date_suffix
from ...memory import format_memory_stamp

class RememberArgs(BaseModel):
    text: str = Field(
        ..., description="Fact to store in long-term memory."
    )
    tags: Optional[List[str]] = Field(
        default=None,
        description="Optional tags for categorizing this memory.",
    )


class RecallArgs(BaseModel):
    query: str = Field(
        ..., description="Search query to retrieve relevant memories."
    )
    k: int = Field(
        5,
        description="How many memories to return.",
        ge=1,
        le=20,
    )


class ForgetArgs(BaseModel):
    query: Optional[str] = Field(
        default=None,
        description="Text or subject identifying memories to delete.",
    )
    memory_id: Optional[str] = Field(
        default=None,
        description="Exact memory ID to delete.",
    )
    current_session: bool = Field(
        default=False,
        description="Delete memories and buffered messages from the current session.",
    )
    all_memories: bool = Field(
        default=False,
        description="Delete every stored memory and session buffer.",
    )
    confirm: bool = Field(
        default=False,
        description="Must be true when all_memories is true and the user explicitly requested it.",
    )


class MemoryListArgs(BaseModel):
    limit: int = Field(20, ge=1, le=50)
    kind: Optional[
        Literal[
            "fact",
            "summary",
            "transcript",
            "imported-chat-gist",
            "imported-memory",
        ]
    ] = None


def _forget_accepts_return_records(memory_manager) -> Optional[bool]:
    try:
        signature = inspect.signature(getattr(memory_manager, "forget"))
    except (TypeError, ValueError):
        return None
    if any(
        parameter.kind is inspect.Parameter.VAR_KEYWORD
        for parameter in signature.parameters.values()
    ):
        return True
    if "return_records" in signature.parameters:
        return True
    return False


def build_remember_tool(memory_manager) -> Optional[StructuredTool]:
    if memory_manager is None:
        return None

    @tool("remember", args_schema=RememberArgs)
    def remember(text: str, tags: Optional[List[str]] = None) -> str:
        """Store a specific fact in long-term memory."""
        memory_id = memory_manager.remember_fact(
            text=text,
            tags=tags,
            session_id=getattr(memory_manager, "current_session_id", None),
            source="agent",
        )
        if memory_id:
            return f"Stored memory (id: {memory_id})."
        return "No memory stored."

    return remember


def build_recall_tool(memory_manager) -> Optional[StructuredTool]:
    if memory_manager is None:
        return None

    @tool("recall", args_schema=RecallArgs)
    def recall(query: str, k: int = 5) -> str:
        """Retrieve relevant long-term memories."""
        memories = memory_manager.retrieve(query, k=int(k))
        if not memories:
            return "No relevant memories found."

        lines = []
        for entry in memories:
            text = entry.get("text") if isinstance(entry, dict) else str(entry)
            if not text:
                continue
            metadata = entry.get("metadata") if isinstance(entry, dict) else None
            kind = ""
            if isinstance(metadata, dict):
                kind = metadata.get("kind", "")
            prefix = f"[{kind}] " if kind else ""
            memory_id = entry.get("id", "") if isinstance(entry, dict) else ""
            identifier = f"(id: {memory_id}) " if memory_id else ""
            stamp = format_memory_stamp(metadata)
            stamp_suffix = f" {stamp}" if stamp else ""
            lines.append(f"- {identifier}{prefix}{text}{stamp_suffix}{memory_entry_date_suffix(entry)}")

        if not lines:
            return "No relevant memories found."

        return "\n".join(lines)

    return recall


def build_memory_list_tool(memory_manager) -> Optional[StructuredTool]:
    if memory_manager is None:
        return None

    @tool("memory_list", args_schema=MemoryListArgs)
    def memory_list(limit: int = 20, kind: Optional[str] = None) -> str:
        """List recent long-term memories so the user can inspect stored data."""
        kinds = [kind] if kind else None
        try:
            memories = memory_manager.list_memories(
                limit=int(limit),
                include_kinds=kinds,
            )
        except Exception as error:
            return f"Memory listing failed: {error}"
        if not memories:
            return "No memories stored."
        lines = []
        for entry in memories:
            metadata = entry.get("metadata", {})
            kind = metadata.get("kind", "") if isinstance(metadata, dict) else ""
            text = entry.get("text", "")
            stamp = format_memory_stamp(metadata)
            stamp_suffix = f" {stamp}" if stamp else ""
            lines.append(f"- (id: {entry.get('id', '')}) [{kind}] {text}{stamp_suffix}{memory_entry_date_suffix(entry)}")
        return "\n".join(lines)

    return memory_list


def build_forget_tool(memory_manager) -> Optional[StructuredTool]:
    if memory_manager is None:
        return None

    @tool("forget", args_schema=ForgetArgs)
    def forget(
        query: Optional[str] = None,
        memory_id: Optional[str] = None,
        current_session: bool = False,
        all_memories: bool = False,
        confirm: bool = False,
    ) -> str:
        """Permanently delete a targeted memory, current session, or all memories."""
        if all_memories and not confirm:
            return "Refusing to delete all memories without explicit confirmation."
        selectors = sum(
            bool(value)
            for value in (memory_id, (query or "").strip(), current_session, all_memories)
        )
        if selectors != 1:
            return "Choose exactly one target: query, memory ID, current session, or all memories."

        session_id = None
        if current_session:
            session_id = getattr(memory_manager, "current_session_id", None)
            if not session_id:
                return "There is no current memory session to forget."

        try:
            accepts_receipts = _forget_accepts_return_records(memory_manager)
            if accepts_receipts is False:
                result = memory_manager.forget(
                    memory_id=memory_id,
                    query=query,
                    session_id=session_id,
                    all_memories=all_memories,
                )
            else:
                result = memory_manager.forget(
                    memory_id=memory_id,
                    query=query,
                    session_id=session_id,
                    all_memories=all_memories,
                    return_records=True,
                )
        except TypeError as error:
            if accepts_receipts is True or "return_records" not in str(error):
                return f"Memory deletion failed: {error}"
            try:
                result = memory_manager.forget(
                    memory_id=memory_id,
                    query=query,
                    session_id=session_id,
                    all_memories=all_memories,
                )
            except Exception as retry_error:
                return f"Memory deletion failed: {retry_error}"
        except Exception as error:
            return f"Memory deletion failed: {error}"
        if isinstance(result, list):
            receipts = result
            deleted = len(result)
        else:
            receipts = []
            deleted = result
        if deleted == 0:
            if current_session:
                return "Current memory session cleared."
            if all_memories:
                return "All memory sessions cleared; no stored memories matched."
            return "No matching memories found."
        noun = "memory" if deleted == 1 else "memories"
        lines = [f"Permanently deleted {deleted} {noun}."]
        for receipt in receipts[:10]:
            kind = receipt.get("kind") or ""
            prefix = f" [{kind}]" if kind else ""
            lines.append(
                f"- (id: {receipt.get('id', '')}){prefix} {receipt.get('text', '')}"
            )
        if len(receipts) > 10:
            lines.append(f"... and {len(receipts) - 10} more deleted.")
        return "\n".join(lines)

    forget.metadata = {"zara_requires_approval": True}
    return forget
