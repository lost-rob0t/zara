"""Shared provider-gadget behavior for windows driving the runtime bridge.

Both desktop conversation surfaces render the same provider gadget and
submit the same catalog/select commands; this mixin keeps one canonical
implementation over the ``bridge``/``provider_gadget``/``command_error_label``
attributes every window already owns.
"""

from __future__ import annotations

import logging
from typing import Optional

from zara.runtime.commands import (
    ConversationPinReceipt,
    PinConversation,
    PinConversationReceipt,
    ProviderCatalogReceipt,
    ProviderSelectionReceipt,
    RequestConversationPin,
    RequestProviderCatalog,
    SelectProvider,
)

LOG = logging.getLogger(__name__)


class ProviderSelectionSupport:
    """Mixin state + handlers; call _init_provider_selection in __init__."""

    def _init_provider_selection(self) -> None:
        self._catalog_request_id: Optional[str] = None
        self._catalog_supported: Optional[bool] = None
        self._selection_requests: dict[str, tuple[str, str]] = {}
        self._pin_requests: dict[str, str] = {}
        self._providers: tuple = ()
        self._active_provider: Optional[str] = None
        self._active_model: Optional[str] = None

    def _submit_ambient(self, command) -> None:
        """Submit an ambient refresh; degrade instead of crashing when the
        runtime is not ready (the gadget stays honest and a later activation
        refreshes again)."""
        try:
            self.bridge.submit(command)
        except Exception as error:
            LOG.warning("[ProviderActions] ambient refresh degraded: %s: %s",
                        type(error).__name__, error)

    def refresh_provider_catalog(self) -> None:
        if self._catalog_request_id is not None or self._catalog_supported is False:
            return
        command = RequestProviderCatalog()
        self._catalog_request_id = command.request_id
        self._submit_ambient(command)

    def select_provider(self, provider: str, model: str) -> Optional[SelectProvider]:
        command = SelectProvider(provider=provider, model=model or None)
        self._selection_requests[command.request_id] = (provider, model)
        self.bridge.submit(command)
        return command

    def pin_current_conversation(self, provider: str, model: str) -> Optional[PinConversation]:
        """Pin the picked provider/model onto the open conversation only."""
        conversation_id = getattr(self, "_current_conversation_id", None)
        if not conversation_id:
            return self.select_provider(provider, model)
        command = PinConversation(
            conversation_id=str(conversation_id), provider=provider, model=model or None
        )
        self._pin_requests[command.request_id] = str(conversation_id)
        self._submit_ambient(command)
        return command

    def refresh_conversation_pin(self, conversation_id: str) -> RequestConversationPin:
        command = RequestConversationPin(conversation_id=conversation_id)
        self._pin_requests[command.request_id] = conversation_id
        self._submit_ambient(command)
        return command

    def _owned_pin_conversation(self, receipt_conversation_id: str) -> bool:
        current = getattr(self, "_current_conversation_id", None)
        return bool(current) and str(receipt_conversation_id) == str(current)

    def _apply_pin_snapshot(
        self,
        provider: str,
        model: str,
        endpoint: str,
        key_source: str,
    ) -> None:
        self._active_provider = provider or None
        self._active_model = model or None
        self._apply_provider_state()

    def _handle_pin_receipt(self, receipt: object) -> bool:
        owned = self._pin_requests.pop(getattr(receipt, "request_id", ""), None)
        if isinstance(receipt, PinConversationReceipt):
            if receipt.applied and self._owned_pin_conversation(receipt.conversation_id):
                self._apply_pin_snapshot(
                    receipt.provider, receipt.model, receipt.endpoint, receipt.key_source
                )
            elif not receipt.applied and owned is not None:
                self.command_error_label.setText(
                    receipt.error or f"Cannot switch to {receipt.provider}"
                )
                self.command_error_label.show()
            return True
        if isinstance(receipt, ConversationPinReceipt):
            if self._owned_pin_conversation(receipt.conversation_id) and receipt.provider:
                self._apply_pin_snapshot(
                    receipt.provider, receipt.model, receipt.endpoint, receipt.key_source
                )
            return True
        if owned is None:
            return False
        self.command_error_label.setText("Provider pin failed")
        self.command_error_label.show()
        return True

    def _apply_provider_state(self) -> None:
        gadget = getattr(self, "provider_gadget", None)
        if gadget is not None:
            gadget.set_catalog(
                self._providers,
                active_provider=self._active_provider,
                active_model=self._active_model,
            )

    def _handle_provider_receipt(self, receipt: object) -> bool:
        if isinstance(receipt, PinConversationReceipt):
            return self._handle_pin_receipt(receipt)
        if isinstance(receipt, ConversationPinReceipt):
            return self._handle_pin_receipt(receipt)
        if isinstance(receipt, ProviderCatalogReceipt):
            self._catalog_request_id = None
            self._catalog_supported = True
            self._providers = tuple(receipt.providers)
            self._active_provider = receipt.active_provider
            self._active_model = receipt.active_model
            self._apply_provider_state()
            return True
        if isinstance(receipt, ProviderSelectionReceipt):
            requested = self._selection_requests.pop(receipt.request_id, None)
            if receipt.applied:
                self._active_provider = receipt.provider
                self._active_model = receipt.model or None
                self.refresh_provider_catalog()
            elif requested is not None:
                provider, model = requested
                self.command_error_label.setText(
                    receipt.error or f"Cannot switch to {provider}"
                )
                self.command_error_label.show()
            self._apply_provider_state()
            return True
        return False

    def _handle_provider_failure(self, request_id: str, message: str) -> bool:
        requested = self._selection_requests.pop(request_id, None)
        pin_conversation = self._pin_requests.pop(request_id, None)
        catalog_stale = request_id == self._catalog_request_id
        if requested is None and not catalog_stale and pin_conversation is None:
            return False
        self._catalog_request_id = None
        if requested is not None or pin_conversation is not None:
            self.command_error_label.setText(message or "Provider selection failed")
            self.command_error_label.show()
        return True


__all__ = ["ProviderSelectionSupport"]
