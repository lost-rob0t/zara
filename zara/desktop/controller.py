"""Process-level controller for the native Zara desktop shell."""

from __future__ import annotations

import concurrent.futures
from typing import Callable, Optional

from PySide6.QtCore import QObject, Qt, QTimer, Signal, Slot
from PySide6.QtWidgets import QApplication

from zara.client import ZaraClient
from zara.config import get_config
from zara.desktop.conversation import ConversationService, ConversationStore
from zara.desktop.file_access import FileAccessControl
from zara.desktop.permissions import ApprovalControl
from zara.desktop.qt_bridge import QtRuntimeBridge
from zara.desktop.state import (
    DesktopRuntimeState,
    DesktopStatus,
    INITIAL_STATUS,
    reduce_runtime_event,
)
from zara.desktop.prolog_studio import ManagedFactStore
from zara.desktop.tray import ZaraTray
from zara.desktop.theme import apply_desktop_theme
from zara.desktop.windows import CopilotPresentation, CopilotWindow, SettingsWindow
from zara.runtime.commands import (
    CommandReceipt,
    ListPeerChats,
    ReadPeerChat,
    RequestPluginCatalog,
    RestartRuntime,
    RunPrologQuery,
)

_PLUGIN_CATALOG_TIMEOUT_SECONDS = 5.0
_REMOTE_CHATS_TIMEOUT_SECONDS = 5.0
_STREAM_FLUSH_INTERVAL_MS = 500


class DesktopController(QObject):
    """Own the desktop shell while delegating assistant work to ZaraClient."""

    diagnostics_requested = Signal()
    desktop_control_requested = Signal(str)
    client_start_completed = Signal(object)

    def __init__(
        self,
        app: QApplication,
        client: ZaraClient,
        bridge: QtRuntimeBridge,
        *,
        tray_factory: Callable[[], ZaraTray] = ZaraTray,
        window_factory: Optional[Callable[[], object]] = None,
        settings_factory: Optional[Callable[[], object]] = None,
        conversation_service: Optional[ConversationService] = None,
        file_access: Optional[FileAccessControl] = None,
        approvals: Optional[ApprovalControl] = None,
    ) -> None:
        super().__init__(app)
        self.app = app
        self.client = client
        # Compatibility alias for existing embedders/tests while #133 migrates
        # callers. New desktop code must use the ZaraClient-facing name.
        self.host = client
        self.bridge = bridge
        self.tray = tray_factory()
        self.quick_window: Optional[CopilotWindow] = None
        self.settings_window: Optional[object] = None
        # One query seam for every desktop surface (Copilot inspector and
        # Settings console): an authenticated ZARA/1 RunPrologQuery submit.
        self.prolog_query = lambda goal, max_solutions: self.client.submit(
            RunPrologQuery(goal=goal, max_solutions=max_solutions)
        )
        self._settings_factory = settings_factory or (
            lambda: SettingsWindow(
                get_config(),
                prolog_query=self.prolog_query,
                catalog_provider=self._plugin_catalog_provider,
            )
        )

        if window_factory is None:
            self.conversation_service = conversation_service or ConversationService(ConversationStore())
            self.window = CopilotWindow(
                self.bridge,
                self.conversation_service,
                prolog_query=self.prolog_query,
                fact_store=self._desktop_fact_store(),
                file_access=file_access,
                approvals=approvals,
            )
            # Transitional API compatibility only: this is the exact same
            # QWidget, not a second renderer or presentation path.
            self.quick_window = self.window
            self.window.conversation_changed.connect(self._on_surface_conversation_changed)
        else:
            self.conversation_service = conversation_service
            self.window = window_factory()

        self.status = INITIAL_STATUS

        self._start_future: Optional[concurrent.futures.Future] = None
        self._quitting = False
        self._finalized = False
        self._restart_request_id: Optional[str] = None

        quick_requested = getattr(self.tray, "quick_requested", None)
        full_chat_requested = getattr(self.tray, "full_chat_requested", None)
        settings_requested = getattr(self.tray, "settings_requested", None)
        if quick_requested is not None and self.quick_window is not None:
            quick_requested.connect(self.toggle_quick_copilot)
            if full_chat_requested is not None:
                full_chat_requested.connect(self.open_full_chat)
        else:
            self.tray.toggle_requested.connect(self.window.toggle_visibility)
        if settings_requested is not None:
            settings_requested.connect(self.open_settings)
        remote_chats_requested = getattr(self.tray, "remote_chats_requested", None)
        if remote_chats_requested is not None:
            remote_chats_requested.connect(self.open_remote_chats)
        self.tray.restart_requested.connect(self.restart_runtime)
        self.tray.diagnostics_requested.connect(self.show_diagnostics)
        self.tray.quit_requested.connect(self.request_quit)

        self.window.restart_requested.connect(self.restart_runtime)
        self.window.diagnostics_requested.connect(self.show_diagnostics)
        window_settings_requested = getattr(self.window, "settings_requested", None)
        if window_settings_requested is not None:
            window_settings_requested.connect(self.open_settings)

        self.desktop_control_requested.connect(self.apply_desktop_control)
        self.client_start_completed.connect(
            self._on_client_start_completed, Qt.ConnectionType.QueuedConnection
        )
        self.bridge.runtime_event.connect(self._on_runtime_envelope)
        self.bridge.command_completed.connect(self._on_command_completed)
        self.bridge.command_failed.connect(self._on_command_failed)
        self.app.aboutToQuit.connect(self._about_to_quit)

        self._stream_flush_timer = QTimer(self)
        self._stream_flush_timer.setInterval(_STREAM_FLUSH_INTERVAL_MS)
        self._stream_flush_timer.timeout.connect(self._flush_streaming_saves)
        self._stream_flush_timer.start()

        self._set_status(INITIAL_STATUS)

    def _flush_streaming_saves(self) -> None:
        """Quiet-period durability flush for coalesced streaming legs (#649)."""
        if self.conversation_service is not None:
            self.conversation_service.flush_streaming_saves()

    def _desktop_fact_store(self):
        """Saved managed facts for the inspector; None when config is unavailable."""
        try:
            config = get_config()
        except Exception:
            return None
        return ManagedFactStore(config.config_dir / "config.pl")

    def _plugin_catalog_provider(self):
        """Canonical plugin catalog for the settings Plugins page (issues #655, #454).

        Shape-aware: an embedded RuntimeHost seam answers directly, while a
        ZaraClient boundary answers through the read-only catalog command
        with a bounded wait. The receipt already carries ``.entries`` (typed
        PluginCatalogEntry projected client-side from the wire) and
        ``.truncated``, so the settings page stays transport-agnostic.
        """
        direct = getattr(self.bridge.host, "plugin_catalog", None)
        if callable(direct):
            return direct()
        future = self.client.submit(RequestPluginCatalog())
        try:
            return future.result(_PLUGIN_CATALOG_TIMEOUT_SECONDS)
        except concurrent.futures.TimeoutError as error:
            raise TimeoutError(
                f"plugin catalog request timed out after "
                f"{_PLUGIN_CATALOG_TIMEOUT_SECONDS:g}s"
            ) from error

    @property
    def quitting(self) -> bool:
        return self._quitting

    def start(self) -> concurrent.futures.Future:
        """Show a reachable desktop surface and start its Zara client."""
        if self._start_future is not None:
            return self._start_future
        if self._quitting or self._finalized:
            self._start_future = concurrent.futures.Future()
            self._start_future.cancel()
            return self._start_future
        self._set_status(INITIAL_STATUS)

        tray_available = self.tray.show_if_available()
        if not tray_available:
            self.window.show_raised()

        try:
            self._start_future = self.client.start()
        except Exception as error:
            self._start_future = concurrent.futures.Future()
            self._start_future.set_exception(error)

        def completed(done: concurrent.futures.Future) -> None:
            if not self._quitting and not self._finalized:
                self.client_start_completed.emit(done)

        self._start_future.add_done_callback(completed)
        return self._start_future

    @Slot(object)
    def _on_client_start_completed(self, future: concurrent.futures.Future) -> None:
        if self._quitting or self._finalized:
            return
        try:
            future.result()
        except Exception as error:
            reason = str(error) or "Client start cancelled"
            self._set_status(
                DesktopStatus(
                    DesktopRuntimeState.DISCONNECTED,
                    f"Cannot connect to Zara: {reason}. "
                    "Check zara-server and desktop connection settings, then reopen Zara desktop.",
                )
            )
            return
        if self.status == INITIAL_STATUS and self._restart_request_id is None:
            self._set_status(DesktopStatus(DesktopRuntimeState.IDLE, "Zara is ready"))

    def show_quick_copilot(self) -> None:
        """Summon the one process-owned Copilot instance."""
        if self.quick_window is None:
            self.window.show_raised()
            return
        self.quick_window.sync_from_shared_state()
        self.quick_window.show_raised()

    def hide_quick_copilot(self) -> None:
        """Hide the process-owned Copilot without changing runtime ownership."""
        if self.quick_window is None:
            self.window.hide()
            return
        self.quick_window.hide()

    def toggle_quick_copilot(self) -> None:
        """Toggle the one process-owned Copilot instance."""
        if self.quick_window is None:
            self.window.toggle_visibility()
            return
        if self.quick_window.isVisible():
            self.quick_window.hide()
            return
        self.show_quick_copilot()

    def apply_desktop_control(self, command: str) -> None:
        """Apply one validated local desktop-control command on the Qt thread."""
        if command == "toggle":
            self.toggle_quick_copilot()
            return
        if command == "show":
            self.show_quick_copilot()
            return
        if command == "hide":
            self.hide_quick_copilot()
            return
        raise ValueError(f"unsupported desktop control command: {command!r}")

    def open_full_chat(self, conversation_id: Optional[str] = None) -> None:
        """Expand the canonical Copilot, optionally selecting one conversation."""
        if self.quick_window is self.window:
            if conversation_id and conversation_id != self.window.current_conversation_id:
                self.window.bind_conversation(conversation_id)
            self.window.set_presentation(CopilotPresentation.EXPANDED)
            self.window.show_raised()
            return
        if conversation_id:
            self.window.open_conversation(conversation_id)
            return
        self.window.show_raised()

    def expand_quick_to_full_chat(self, conversation_id: Optional[str] = None) -> None:
        """Expand the canonical Copilot without copying or resubmitting state."""
        if self.quick_window is self.window:
            self.open_full_chat(conversation_id)
            return
        if self.quick_window is None:
            self.open_full_chat(conversation_id)
            return
        target = conversation_id or self.quick_window.current_conversation_id
        self.open_full_chat(target)
        self.quick_window.hide()

    def open_settings(self) -> None:
        """Create one reusable settings workspace and apply live theme previews."""
        if self.settings_window is None:
            self.settings_window = self._settings_factory()
            theme_signal = getattr(self.settings_window, "theme_preview_requested", None)
            if theme_signal is not None:
                theme_signal.connect(self.apply_theme)
            restart_signal = getattr(self.settings_window, "restart_requested", None)
            if restart_signal is not None:
                restart_signal.connect(self.restart_runtime)
        self.settings_window.show_raised()

    def apply_theme(self, theme_key: str) -> None:
        """Preview one registered theme across every open desktop surface."""
        apply_desktop_theme(self.app, theme_key)
        for surface in (self.window, self.quick_window):
            refresh = getattr(surface, "refresh_code_theme", None)
            if callable(refresh):
                refresh(theme_key)

    def restart_runtime(self) -> None:
        if self._quitting or self._finalized or self._restart_request_id is not None:
            return
        command = RestartRuntime()
        self._restart_request_id = command.request_id
        self._set_status(
            DesktopStatus(
                DesktopRuntimeState.STARTING,
                "Restarting Zara runtime…",
            )
        )
        try:
            self.bridge.submit(command)
        except Exception as error:
            self._on_command_failed(command.request_id, str(error))

    def show_diagnostics(self) -> None:
        """Expose a stable hook until the full diagnostics surface lands in #92."""
        self.window.show_raised()
        self.diagnostics_requested.emit()

    def remote_chat_list_provider(self):
        """Chat listing for the connected peer (embedded seam or ZARA/1)."""

        direct = getattr(self.bridge.host, "chat_list", None)
        if callable(direct):
            return direct()
        future = self.client.submit(ListPeerChats())
        try:
            return future.result(_REMOTE_CHATS_TIMEOUT_SECONDS)
        except concurrent.futures.TimeoutError as error:
            raise TimeoutError(
                f"remote chat list request timed out after "
                f"{_REMOTE_CHATS_TIMEOUT_SECONDS:g}s"
            ) from error

    def remote_chat_read_provider(self, conversation_id: str):
        direct = getattr(self.bridge.host, "chat_record", None)
        if callable(direct):
            return direct(conversation_id)
        future = self.client.submit(ReadPeerChat(conversation_id=conversation_id))
        try:
            return future.result(_REMOTE_CHATS_TIMEOUT_SECONDS)
        except concurrent.futures.TimeoutError as error:
            raise TimeoutError(
                f"remote chat read request timed out after "
                f"{_REMOTE_CHATS_TIMEOUT_SECONDS:g}s"
            ) from error

    def open_remote_chats(self) -> None:
        """Browse the chats the connected peer (device/daemon) holds."""
        from zara.desktop.windows.remote_chats import RemoteChatsDialog

        if getattr(self, "_remote_chats_dialog", None) is None:
            self._remote_chats_dialog = RemoteChatsDialog(
                chat_list_provider=self.remote_chat_list_provider,
                chat_read_provider=self.remote_chat_read_provider,
            )
        self._remote_chats_dialog.refresh()
        self._remote_chats_dialog.show_raised()

    def request_quit(self) -> None:
        """Disconnect this desktop client without stopping a shared daemon."""
        if self._quitting:
            return
        self._quitting = True
        self.tray.quit_action.setEnabled(False)
        self._finalize_quit()

    def _on_surface_conversation_changed(self, update) -> None:
        if self.conversation_service is None:
            return
        if self.quick_window is self.window:
            self.window.sync_from_shared_state()
            return
        self.window.apply_conversation_update(update)
        if getattr(update, "metadata_changed", False) or getattr(update, "full_reload", False):
            self.window.refresh_history()
        if self.quick_window is not None:
            self.quick_window.sync_from_shared_state()

    def _on_runtime_envelope(self, envelope) -> None:
        if self._quitting or self._finalized:
            return
        event = getattr(envelope, "event", None)
        if event is None:
            return
        self._set_status(reduce_runtime_event(self.status, event))
        if self.conversation_service is not None:
            update = self.conversation_service.apply_event(event)
            if self.quick_window is self.window:
                self.window.sync_from_shared_state(event)
            else:
                self.window.apply_conversation_update(update)
                if self.quick_window is not None:
                    self.quick_window.sync_from_shared_state(event)

    def _on_command_completed(self, receipt) -> None:
        if self._quitting or self._finalized:
            return
        update = None
        if self.conversation_service is not None and isinstance(receipt, CommandReceipt):
            update = self.conversation_service.bind_receipt(receipt)
            if self.quick_window is self.window:
                self.window.handle_command_completed(receipt)
            else:
                self.window.handle_command_completed(receipt, update)
                if self.quick_window is not None:
                    self.quick_window.handle_command_completed(receipt)
        self._resync_conversation_surfaces()

        request_id = getattr(receipt, "request_id", None)
        if self._restart_request_id is not None and request_id == self._restart_request_id:
            self._restart_request_id = None
            if self.status.state is DesktopRuntimeState.STARTING:
                self._set_status(DesktopStatus(DesktopRuntimeState.IDLE, "Zara is ready"))

    def _on_command_failed(self, request_id: str, message: str) -> None:
        if self._quitting or self._finalized:
            return
        if self.conversation_service is not None:
            update = self.conversation_service.mark_command_failed(request_id, message)
            if self.quick_window is self.window:
                self.window.handle_command_failed(request_id, message)
            else:
                self.window.handle_command_failed(request_id, message, update)
                if self.quick_window is not None:
                    self.quick_window.handle_command_failed(request_id, message)
        self._resync_conversation_surfaces()

        if request_id == self._restart_request_id:
            self._restart_request_id = None
            self._set_status(
                DesktopStatus(
                    DesktopRuntimeState.ERROR,
                    message or "Runtime restart failed",
                )
            )

    def _resync_conversation_surfaces(self) -> None:
        if self.conversation_service is None:
            return
        if self.quick_window is self.window:
            self.window.sync_from_shared_state()
            return
        self.window.apply_conversation_update(None)
        if self.quick_window is not None:
            self.quick_window.sync_from_shared_state()

    def _set_status(self, status: DesktopStatus) -> None:
        self.status = status
        self.tray.set_status(status)
        self.window.set_status(status)
        if self.quick_window is not None and self.quick_window is not self.window:
            self.quick_window.set_status(status)

    def _close_client(self) -> None:
        close = getattr(self.client, "close", None)
        if callable(close):
            close()
            return
        # Temporary compatibility for legacy RuntimeHost injection. Normal
        # application construction always supplies a ZaraClient.
        shutdown = getattr(self.client, "shutdown", None)
        if callable(shutdown):
            shutdown("desktop standalone compatibility exit")

    def _close_surfaces(self) -> None:
        self.bridge.close()
        self.tray.hide()
        self.window.prepare_for_quit()
        self.window.close()
        if self.quick_window is not None and self.quick_window is not self.window:
            self.quick_window.prepare_for_quit()
            self.quick_window.close()
        if self.settings_window is not None:
            self.settings_window.prepare_for_quit()
            self.settings_window.close()

    def _finalize_quit(self) -> None:
        if self._finalized:
            return
        # Mark finalized before QApplication.quit() emits aboutToQuit, keeping
        # cleanup idempotent and preventing a second client close.
        self._finalized = True
        # The runtime stream dies with the client: drain deferred streaming
        # writes first or quitting mid-stream loses up to one flush interval
        # of assistant text (#649 review follow-up).
        self._flush_streaming_saves()
        try:
            self._close_client()
        finally:
            self._close_surfaces()
        self.app.quit()

    def _about_to_quit(self) -> None:
        """Best-effort client/surface cleanup for non-tray application exits."""
        if self._finalized:
            return
        self._finalized = True
        self._flush_streaming_saves()
        try:
            self._close_client()
        finally:
            self._close_surfaces()
