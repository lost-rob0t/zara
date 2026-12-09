% Durable planned-work markers for the agent chat (dots-style) system.
%
% Provenance: operator direction 2026-12-08 — subagent chats render as normal
% chats in the UI, the parent thread shows a compact sub-chat thread view, the
% agent chats support many concurrent spawned agents, and Zara eventually gets
% one persistent primary chat like ChatGPT's one-primary-dot model.
%
% These facts mark work that is planned but not started. When a planned
% milestone starts, promote it into .prolog/kb/slice_contract.pl (new active
% milestone with slices/tasks/gates) so CI enforces completion. Do not delete
% planned facts; append promoted(PlannedMilestone, Milestone) when promoted.

:- dynamic(promoted/2).

planned_milestone(subagent_chat_hub,
    "Concrete ChatHub implementation behind the chat tool seam").

planned_slice(subagent_chat_hub, 1,
    "ChatHub with durable threads over daemon conversation state; chat_ids openable as normal conversations; tools share the existing tool-approval policy").

planned_slice(subagent_chat_hub, 2,
    "Sub-chat thread view on BOTH surfaces (desktop renders it; Android mirrors it in Compose with contract parity per the desktop/Android UI mirroring rule), and subagent chats render as normal chats on each").

planned_slice(subagent_chat_hub, 3,
    "Many concurrent subagent chats (spawn limit, per-chat steering/context/interrupt/pause/resume/stop actions wired end-to-end)").

planned_milestone(primary_persistent_chat,
    "Zara gets one persistent always-on chat of its own (primary dot model)").

planned_slice(primary_persistent_chat, 1,
    "One long-lived persistent Zara chat that carries context across sessions and can work between conversations").

promoted_marker_location(wiki, "wiki/agent-chat-tools.org").
promoted_marker_location(changelog, "CHANGELOG.md").
