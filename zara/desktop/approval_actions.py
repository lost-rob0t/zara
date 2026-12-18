"""Shared approval-decision behavior for windows driving the runtime bridge.

Both desktop conversation surfaces submit the same decisions and fetch the
same on-demand inputs; this mixin keeps one canonical implementation over the
``bridge``/``conversations``/``approval_bar``/``command_error_label`` surface
attributes every window already owns.
"""

from __future__ import annotations

from zara.runtime.commands import (
    AllowToolAlways,
    ApprovalInputsReceipt,
    ApprovalPolicyReceipt,
    ApproveTool,
    ClearToolAlways,
    FetchApprovalInputs,
    FileAccessReceipt,
    RejectTool,
)

_DECISION_HISTORY_TOKENS = {"once": "allow", "always": "always", "reject": "deny"}


class ApprovalDecisionSupport:
    """Mixin state + handlers; call _init_approval_decisions in __init__.

    Windows mixing this in own ``bridge``, ``conversations``, ``approval_bar``,
    ``permission_chip``, ``command_error_label``, ``current_conversation_id``,
    and optionally ``_approvals``/``_file_access`` ports.
    """

    _approval_requests: dict[str, str]
    _inputs_requests: dict[str, str]
    _fetched_inputs: set[str]
    _revocation_requests: dict[str, str]

    def _init_approval_decisions(self) -> None:
        self._approval_requests = {}
        self._inputs_requests = {}
        self._fetched_inputs = set()
        self._revocation_requests = {}

    def revoke_tool_always(self, tool_name: str) -> None:
        control = getattr(self, "_approvals", None)
        if control is None or not control.available() or not tool_name:
            return
        command = ClearToolAlways(
            conversation_id=self.current_conversation_id, tool_name=tool_name
        )
        self._revocation_requests[command.request_id] = tool_name
        try:
            self.bridge.submit(command)
        except Exception as error:
            self._revocation_requests.pop(command.request_id, None)
            self.command_error_label.setText(str(error) or "Tool revocation failed")
            self.command_error_label.show()

    def _decide_approval(self, tool_run_id: str, decision: str) -> None:
        state = self.conversations.get_state(self.current_conversation_id)
        request = state.pending_approvals.get(tool_run_id)
        if request is None:
            self._refresh_approval_bar()
            return
        if decision == "always":
            command = AllowToolAlways(
                conversation_id=self.current_conversation_id,
                tool_name=request.tool_name,
                tool_run_id=tool_run_id,
            )
        elif decision == "reject":
            command = RejectTool(tool_run_id=tool_run_id)
        else:
            command = ApproveTool(tool_run_id=tool_run_id)
        self._approval_requests[command.request_id] = tool_run_id
        self.bridge.submit(command)
        history_bar = getattr(self, "approval_history_bar", None)
        if history_bar is not None:
            history_bar.record_decision(
                request.tool_name, _DECISION_HISTORY_TOKENS[decision], tool_run_id
            )

    def _fetch_approval_inputs(self, tool_run_id: str) -> None:
        if tool_run_id in self._fetched_inputs:
            return
        self._fetched_inputs.add(tool_run_id)
        command = FetchApprovalInputs(tool_run_id=tool_run_id)
        self._inputs_requests[command.request_id] = tool_run_id
        self.bridge.submit(command)

    def _refresh_approval_bar(self, force: bool = False) -> None:
        if self.current_conversation_id is None:
            self.approval_bar.set_requests(())
            return
        requests = self.conversations.pending_approvals(self.current_conversation_id)
        self.approval_bar.set_requests(requests, force=force)
        for request in requests:
            self._fetch_approval_inputs(request.tool_run_id)

    def _handle_approval_receipt(self, receipt: object) -> bool:
        request_id = getattr(receipt, "request_id", None)
        revoked_tool = None
        if request_id is not None:
            self._approval_requests.pop(request_id, None)
            revoked_tool = self._revocation_requests.pop(request_id, None)
        if isinstance(receipt, ApprovalPolicyReceipt):
            control = getattr(self, "_approvals", None)
            if control is not None and control.ingest_receipt(receipt):
                self.sync_permission_scopes()
            if revoked_tool is not None:
                if receipt.revoked:
                    self.command_error_label.hide()
                else:
                    self.command_error_label.setText(
                        receipt.detail
                        or f"no matching allow-always grant for {revoked_tool}"
                    )
                    self.command_error_label.show()
            return True
        if isinstance(receipt, FileAccessReceipt):
            control = getattr(self, "_file_access", None)
            if control is not None and control.ingest_receipt(receipt):
                self.sync_permission_scopes()
            return True
        if not isinstance(receipt, ApprovalInputsReceipt):
            return False
        request_id = getattr(receipt, "request_id", None)
        tool_run_id = self._inputs_requests.pop(request_id, None)
        if tool_run_id is not None:
            self.approval_bar.set_inputs(tool_run_id, receipt.inputs)
        return True

    def _handle_approval_failure(self, request_id: str, message: str) -> bool:
        if request_id in self._revocation_requests:
            self._revocation_requests.pop(request_id)
            self.command_error_label.setText(message or "Tool revocation failed")
            self.command_error_label.show()
            self.sync_permission_scopes()
            return True
        control = getattr(self, "_approvals", None)
        if control is not None and control.handle_failure(request_id):
            self.command_error_label.setText(message or "Approval policy change failed")
            self.command_error_label.show()
            self.sync_permission_scopes()
            return True
        file_control = getattr(self, "_file_access", None)
        if file_control is not None and file_control.handle_failure(request_id):
            self.command_error_label.setText(message or "File access change failed")
            self.command_error_label.show()
            self.sync_permission_scopes()
            return True
        if request_id not in self._approval_requests:
            self._inputs_requests.pop(request_id, None)
            return False
        self._approval_requests.pop(request_id)
        self.command_error_label.setText(message or "Approval decision failed")
        self.command_error_label.show()
        self._refresh_approval_bar(force=True)
        return True

    def set_approval_policy(self, policy: str) -> None:
        if getattr(self, "_approvals", None) is None:
            return
        error = self._approvals.set_policy(self.current_conversation_id, policy)
        if error:
            self.command_error_label.setText(error)
            self.command_error_label.show()
        self.sync_permission_scopes()

    def set_file_mode(self, mode: str) -> None:
        if getattr(self, "_file_access", None) is None:
            return
        error = self._file_access.set_mode(self.current_conversation_id, mode)
        if error:
            self.command_error_label.setText(error)
            self.command_error_label.show()
        self.sync_permission_scopes()

    def sync_permission_scopes(self) -> None:
        approval_policy = None
        allowed_count = 0
        allowed_tools: tuple[str, ...] = ()
        approvals = getattr(self, "_approvals", None)
        if approvals is not None and approvals.available():
            if hasattr(approvals, "needs_prime") and approvals.needs_prime(self.current_conversation_id):
                approvals.prime(self.current_conversation_id)
            approval_policy = approvals.policy_for(self.current_conversation_id)
            allowed_tools = tuple(approvals.allowed_tools(self.current_conversation_id))
            allowed_count = len(allowed_tools)
        file_mode = None
        file_access = getattr(self, "_file_access", None)
        if file_access is not None and file_access.available():
            if hasattr(file_access, "needs_prime") and file_access.needs_prime(self.current_conversation_id):
                file_access.prime(self.current_conversation_id)
            file_mode = file_access.mode_for(self.current_conversation_id)
        chip = self.permission_chip
        if approval_policy is None and file_mode is None:
            chip.hide()
            return
        chip.set_scopes(
            approval_policy=approval_policy or "ask",
            file_mode=file_mode,
            allowed_count=allowed_count,
            allowed_tools=allowed_tools,
        )
        chip.show()


    def resync_permissions_when_unprimed(self) -> None:
        """Retry daemon priming cheaply on status changes until receipts land."""
        for control in (
            getattr(self, "_approvals", None),
            getattr(self, "_file_access", None),
        ):
            if (
                control is not None
                and hasattr(control, "needs_prime")
                and control.needs_prime(self.current_conversation_id)
            ):
                self.sync_permission_scopes()
                return


__all__ = ["ApprovalDecisionSupport"]
