"""
Tool registry for agent function calling.

Uses LangChain tools directly. The old custom registry is deprecated.
"""

import logging
import sys
from collections.abc import Mapping
from pathlib import Path
from typing import Dict, List, Optional, Any, TYPE_CHECKING

from langchain_core.tools import BaseTool as LangChainTool

from ..approval import valid_tool_name
from ..tool_cancellation import bind_tool_cancellation_transport, original_tool
from .file_access import FileAccessMode, current_file_access_conversation
from .file_tools import FILE_WRITE_TOOL_NAMES

logger = logging.getLogger(__name__)

if TYPE_CHECKING:
    from ...config import ZaraConfig


TODO_TOOL_NAMES = frozenset(
    {
        "list_todos",
        "add_todo",
        "edit_todo",
        "complete_todo",
        "reopen_todo",
        "delete_todo",
        "search_todos",
        "schedule_todo",
        "export_todos",
    }
)

CODE_SESSION_TOOL_NAMES = frozenset(
    {
        "code_session_start",
        "code_session_send",
        "code_session_read",
        "code_session_list",
        "code_session_stop",
    }
)

_APPROVAL_REQUIRED_METADATA_KEY = "zara_requires_approval"
_APPROVAL_CLASSIFIER_METADATA_KEY = "zara_approval_classifier"

logger = logging.getLogger(__name__)
def _tool_requires_approval(tool: LangChainTool) -> bool:
    metadata = getattr(tool, "metadata", None)
    if metadata is None:
        return False
    marker = metadata.get(_APPROVAL_REQUIRED_METADATA_KEY, False)
    if not isinstance(marker, bool):
        raise ValueError("zara_requires_approval tool metadata must be true or false")
    return marker


def _tool_approval_classifier(tool: LangChainTool):
    metadata = getattr(tool, "metadata", None)
    if metadata is None:
        return None
    classifier = metadata.get(_APPROVAL_CLASSIFIER_METADATA_KEY)
    if classifier is not None and not callable(classifier):
        raise ValueError("zara_approval_classifier tool metadata must be callable")
    return classifier




def ensure_roots_within_repository(file_tool_config: Dict[str, Any], repo_root: Path) -> None:
    """Fail closed: declared roots must stay within the selected repository."""
    for root in (*file_tool_config["readable_roots"], *file_tool_config["writable_roots"]):
        if not root.resolve().is_relative_to(repo_root.resolve()):
            raise ValueError("file tool root must remain within the selected repository")

def drop_untrusted_project_skill_roots(roots: List[Path], repo_root: Path) -> List[Path]:
    """Keep only skill roots outside the repository (review r4847644968).

    Consulting a repo skill executes its Prolog directives, so repo
    content (<repo>/.zara/skills and <repo>/skills/runtime) is skipped
    until skills.trust_project_skills is true. Operator-owned roots —
    the XDG global directory, the installed prefix, and configured
    prolog_search_paths — live outside the repository and survive.
    """

    repo_resolved = repo_root.resolve()
    trusted = []
    skipped = []
    for root in roots:
        try:
            inside_repo = root.resolve().is_relative_to(repo_resolved)
        except OSError:
            # A resolve failure is unknown state for a security gate:
            # fail closed and treat the root as inside the repository
            # (review 21716 finding 7).
            inside_repo = True
        if inside_repo:
            skipped.append(root)
        else:
            trusted.append(root)
    if skipped:
        logger.warning(
            "Project skill roots skipped (skills.trust_project_skills=false): %s",
            [str(root) for root in skipped],
        )
    return trusted

class ToolRegistry:
    """Central registry for all agent tools."""

    def __init__(self, prolog_engine=None, config: Optional["ZaraConfig"] = None):
        self.prolog_engine = prolog_engine
        self.config = config
        self._tools: Dict[str, LangChainTool] = {}
        self._mcp_manager: Any = None
        approval_config = config.get_section("tool_approval") if config else {}
        self._configured_approval_required = frozenset(
            str(name) for name in approval_config.get("required_tools", [])
        )
        self._registered_approval_required: set[str] = set()
        self._file_access_policy = None
        self._approval_policy = None

    def attach_file_access_policy(self, policy) -> None:
        """Bind the single per-chat file access policy authority."""

        self._file_access_policy = policy

    @property
    def file_access_policy(self):
        return self._file_access_policy

    def attach_approval_policy(self, policy) -> None:
        """Bind the single per-chat approval policy authority."""

        self._approval_policy = policy

    @property
    def approval_policy(self):
        return self._approval_policy

    def register_tool(self, tool: LangChainTool):
        if not valid_tool_name(tool.name):
            raise ValueError("tool name is invalid")
        if tool.name in self._tools:
            raise ValueError(f"Tool '{tool.name}' already registered")
        requires_approval = _tool_requires_approval(tool)
        bound_tool = bind_tool_cancellation_transport(tool)
        self._tools[bound_tool.name] = bound_tool
        if requires_approval:
            self._registered_approval_required.add(bound_tool.name)

    def unregister_tool(self, name: str) -> Optional[LangChainTool]:
        tool = self._tools.pop(name, None)
        self._registered_approval_required.discard(name)
        return original_tool(tool)

    def register_tools(self, tools: List[LangChainTool]):
        pending = list(tools)
        names = [tool.name for tool in pending]
        if any(not valid_tool_name(name) for name in names):
            raise ValueError("tool name is invalid")
        duplicate_names = sorted({name for name in names if names.count(name) > 1})
        existing_names = sorted(set(names).intersection(self._tools))
        conflicts = duplicate_names + existing_names
        if conflicts:
            raise ValueError(f"Tool '{conflicts[0]}' already registered")

        required_names = [
            tool.name for tool in pending if _tool_requires_approval(tool)
        ]
        bound_tools = [bind_tool_cancellation_transport(tool) for tool in pending]
        self._tools.update((tool.name, tool) for tool in bound_tools)
        self._registered_approval_required.update(required_names)

    def unregister_tools(self, names: List[str]) -> None:
        for name in names:
            self._tools.pop(name, None)
            self._registered_approval_required.discard(name)

    def get_tool(self, name: str) -> Optional[LangChainTool]:
        return self._tools.get(name)

    def list_tools(self) -> List[str]:
        return list(self._tools.keys())

    def to_langchain_tools(self) -> List[LangChainTool]:
        return list(self._tools.values())

    def requires_approval(
        self,
        name: str,
        conversation_id: Optional[str] = None,
        args: Optional[Mapping[str, Any]] = None,
    ) -> bool:
        policy = self._approval_policy
        if policy is not None and conversation_id:
            if policy.policy_for(conversation_id) == "allow_all":
                return False
            if policy.allows_tool(conversation_id, name):
                return False
        if (
            name in self._configured_approval_required
            or name in self._registered_approval_required
        ):
            return True
        tool = self._tools.get(name)
        if tool is not None:
            if _tool_requires_approval(tool):
                return True
            classifier = _tool_approval_classifier(tool)
            if classifier is not None:
                # Args-driven classification: the tool runs only when the
                # classifier (KB-backed) says this specific call reaches
                # effects. Without args the answer is unknown, so the gate
                # fails closed.
                if args is None:
                    return True
                try:
                    if classifier(dict(args)):
                        return True
                except Exception as error:
                    logger.warning(
                        "Approval classifier for %s failed; failing closed: %s",
                        name,
                        error,
                    )
                    return True
        policy = self._file_access_policy
        if policy is not None and name in FILE_WRITE_TOOL_NAMES:
            scope = (
                conversation_id
                if conversation_id is not None
                else current_file_access_conversation()
            )
            return policy.effective_mode(scope) is FileAccessMode.ASK
        return False

    def invoke_composed_tool(self, name: str, request: Mapping[str, Any]) -> Any:
        """Invoke one registry-owned tool without bypassing approval policy."""
        if not isinstance(request, Mapping):
            raise TypeError("composed tool request must be a mapping")
        if self.requires_approval(name):
            raise PermissionError(
                "tool requires canonical interactive approval and cannot be invoked directly"
            )
        if (
            name in FILE_WRITE_TOOL_NAMES
            and current_file_access_conversation() is None
        ):
            # The per-chat policy is the single write authority and this call
            # has no acting conversation to resolve it against, while the
            # composed path has no interactive approval channel: fail closed.
            raise PermissionError(
                "composed file write has no bound conversation scope to resolve the per-chat policy"
            )
        tool = self.get_tool(name)
        if tool is None:
            raise LookupError("tool is unavailable")
        return tool.invoke(dict(request))

    async def prepare_async(self) -> None:
        if self.config is None:
            return
        if self._mcp_manager is None:
            # MCP configuration lives under the config directory; a minimal
            # config without one has nothing to start.
            if getattr(self.config, "config_dir", None) is None:
                return
            from ...mcp import MCPManager

            self._mcp_manager = MCPManager(self.config, self)
        await self._mcp_manager.ensure_started()

    def dynamic_system_context(self) -> Optional[str]:
        if self._mcp_manager is None:
            return None
        return self._mcp_manager.system_context()

    async def shutdown_async(self) -> None:
        if self._mcp_manager is not None:
            await self._mcp_manager.shutdown()
            self._mcp_manager = None

    def load_builtin_tools(self, memory_manager=None, context_skills_provider=None):
        """Load built-ins and apply subsystem-level capability toggles."""
        from .builtin_tools import get_builtin_tools
        from pathlib import Path

        from .file_tools import resolve_writable_repo
        from .expert_tools import (
            DEFAULT_HANDLERS,
            build_expert_registry,
            resolve_expert_roots,
            workspace_identity,
        )
        from ...python_skills import python_skills
        from ...coding.skills import configure_manager
        from ...coding.sessions import CodingSessionManager

        repo_root = Path(__file__).resolve().parents[3]
        tool_config = self.config.get_tool_config() if self.config else {}
        todo_config = self.config.get_section("todo") if self.config else {}
        file_tool_config = None
        file_skill_names = None
        if self.config and tool_config.get("file_tools", False):
            file_tools_section = self.config.get_section("file_tools")
            declared_repository = file_tools_section.get("repository")
            if declared_repository is not None and self.prolog_engine is not None:
                # Operator declared a Prolog-resolved repository: fail closed
                # on policy ambiguity (377's file_repository contract).
                repo_root = resolve_writable_repo(self.prolog_engine, declared_repository)
                file_tool_config = self.config.get_file_tool_config(repo_root)
                # Fail closed: under a Prolog-resolved repository, declared
                # roots must stay within it (repository policy confinement).
                ensure_roots_within_repository(file_tool_config, repo_root)
                rows = self.prolog_engine.query_all(
                    "file_skill_resolver:resolved_tool(Skill, Tool)"
                )
                file_skill_names = {row["Tool"] for row in rows}
                declared = {"read_file", "write_file", "diff_file", "list_dir"}
                if not file_skill_names or not file_skill_names <= declared:
                    raise ValueError("Prolog file skill declarations are invalid")
            else:
                # No declared repository (or no engine): config-driven sandbox
                # against the file-based repo root (372's contract).
                file_tool_config = self.config.get_file_tool_config(repo_root)

        expert_config = None
        if self.config:
            experts_config_getter = getattr(self.config, "get_experts_config", None)
            if not callable(experts_config_getter):
                experts_config = {}
            else:
                experts_config = experts_config_getter()
            if experts_config.get("enabled"):
                try:
                    expert_config = {
                        "registry": build_expert_registry(handlers=DEFAULT_HANDLERS),
                        "roots": resolve_expert_roots(
                            repo_root,
                            experts_config["extra_roots"],
                        ),
                        "workspace": workspace_identity(repo_root),
                    }
                except Exception as error:
                    logger.warning(
                        "Expert tools disabled: canonical registry seeding failed: %r",
                        error,
                    )

        skill_registry = None
        skills_config = self.config.get_section("skills") if self.config else {}
        skills_enabled = skills_config.get("enabled", True)
        if not isinstance(skills_enabled, bool):
            raise ValueError("skills.enabled must be boolean")
        prolog_skills_enabled = skills_config.get("prolog_enabled", True)
        if not isinstance(prolog_skills_enabled, bool):
            raise ValueError("skills.prolog_enabled must be boolean")
        trust_project_skills = skills_config.get("trust_project_skills", False)
        if not isinstance(trust_project_skills, bool):
            raise ValueError("skills.trust_project_skills must be boolean")
        if self.prolog_engine is not None and skills_enabled and prolog_skills_enabled:
            search_paths = skills_config.get("prolog_search_paths", [])
            if not isinstance(search_paths, list) or any(
                not isinstance(path, str) or not path.strip()
                for path in search_paths
            ):
                raise ValueError(
                    "skills.prolog_search_paths must be a list of non-empty strings"
                )
            from ...prolog_skills import PrologSkillRegistry, resolve_skill_roots

            try:
                roots = resolve_skill_roots(repo_root, search_paths)
                bundled_candidates = [
                    repo_root / "skills" / "runtime",
                    Path(sys.prefix) / "share/zarathushtra/skills/runtime",
                ]
                for bundled in bundled_candidates:
                    if not bundled.is_dir():
                        continue
                    resolved = bundled.resolve()
                    if resolved not in roots:
                        roots.append(resolved)
                if not trust_project_skills:
                    roots = drop_untrusted_project_skill_roots(roots, repo_root)
                skill_registry = PrologSkillRegistry(
                    self.prolog_engine,
                    roots,
                    repo_root=repo_root,
                )
                skill_registry.discover()
            except Exception as error:
                logger.warning("Skill tools disabled: %r", error)
                skill_registry = None

        todos_enabled = todo_config.get("enabled", True)
        if not isinstance(todos_enabled, bool):
            raise ValueError("todo.enabled must be true or false")

        python_skills.set_todo_enabled(todos_enabled)
        if self.prolog_engine is not None:
            enabled_atom = "true" if todos_enabled else "false"
            self.prolog_engine.query_once(
                f"kb_intents:set_todo_intents_enabled({enabled_atom})"
            )

        if not todos_enabled:
            logger.info(
                "Built-in todo tools, Python skills, and intents disabled by todo.enabled=false"
            )

        coding_config = self.config.get_section("coding_agents") if self.config else {}
        coding_enabled = coding_config.get("enabled", False)
        if not isinstance(coding_enabled, bool):
            raise ValueError("coding_agents.enabled must be true or false")

        python_skills.set_coding_enabled(coding_enabled)
        if self.prolog_engine is not None:
            coding_atom = "true" if coding_enabled else "false"
            self.prolog_engine.query_once(
                f"kb_intents:set_coding_intents_enabled({coding_atom})"
            )

        code_session_manager = None
        if coding_enabled:
            code_session_manager = CodingSessionManager(
                self.config.get_coding_agents_config()
            )
            configure_manager(code_session_manager)
        elif not coding_enabled and coding_config:
            logger.info(
                "Coding session tools, skills, and intents disabled by "
                "coding_agents.enabled=false"
            )

        all_tools = get_builtin_tools(
            self.prolog_engine,
            memory_manager=memory_manager,
            file_tool_config=file_tool_config,
            file_access_policy=self._file_access_policy,
            expert_config=expert_config,
            code_session_manager=code_session_manager,
            skill_registry=skill_registry,
            context_skills_provider=context_skills_provider,
            web_config=self.config.get_section("web") if self.config else None,
        )
        if file_skill_names is not None:
            all_tools = [
                tool for tool in all_tools
                if tool.name not in {"read_file", "write_file", "diff_file", "list_dir"}
                or tool.name in file_skill_names
            ]
        if not todos_enabled:
            all_tools = [tool for tool in all_tools if tool.name not in TODO_TOOL_NAMES]
        if not coding_enabled:
            all_tools = [
                tool for tool in all_tools if tool.name not in CODE_SESSION_TOOL_NAMES
            ]

        if self.config:
            tools_to_register = [
                tool for tool in all_tools
                if tool_config.get(tool.name, True)
            ]
        else:
            tools_to_register = all_tools

        self.register_tools(tools_to_register)

    def load_user_tools(self, plugin_dir: str):
        from .loader import load_plugins

        tools = load_plugins(plugin_dir, self.prolog_engine)
        try:
            self.register_tools(tools)
        except ValueError as error:
            logger.warning("Skipping conflicting tools from %s: %s", plugin_dir, error)
