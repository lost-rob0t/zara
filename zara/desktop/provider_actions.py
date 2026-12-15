"""Shared provider-gadget behavior for windows driving the runtime bridge.

Both desktop conversation surfaces render the same provider gadget and
submit the same catalog/select commands; this mixin keeps one canonical
implementation over the ``bridge``/``provider_gadget``/``command_error_label``
attributes every window already owns.
"""

from __future__ import annotations

from typing import Optional

from zara.runtime.commands import (
    ProviderCatalogReceipt,
    ProviderSelectionReceipt,
    RequestProviderCatalog,
    SelectProvider,
)


class ProviderSelectionSupport:
    """Mixin state + handlers; call _init_provider_selection in __init__."""

    def _init_provider_selection(self) -> None:
        self._catalog_request_id: Optional[str] = None
        self._catalog_supported: Optional[bool] = None
        self._selection_requests: dict[str, tuple[str, str]] = {}
        self._providers: tuple = ()
        self._active_provider: Optional[str] = None
        self._active_model: Optional[str] = None

    def refresh_provider_catalog(self) -> None:
        if self._catalog_request_id is not None or self._catalog_supported is False:
            return
        command = RequestProviderCatalog()
        self._catalog_request_id = command.request_id
        self.bridge.submit(command)

    def select_provider(self, provider: str, model: str) -> Optional[SelectProvider]:
        command = SelectProvider(provider=provider, model=model or None)
        self._selection_requests[command.request_id] = (provider, model)
        self.bridge.submit(command)
        return command

    def _apply_provider_state(self) -> None:
        gadget = getattr(self, "provider_gadget", None)
        if gadget is not None:
            gadget.set_catalog(
                self._providers,
                active_provider=self._active_provider,
                active_model=self._active_model,
            )
        label = getattr(self, "provider_label", None)
        if label is not None and self._active_provider:
            model = self._active_model or "default"
            label.setText(f"Provider: {self._active_provider}/{model}")

    def _handle_provider_receipt(self, receipt: object) -> bool:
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
        catalog_stale = request_id == self._catalog_request_id
        if requested is None and not catalog_stale:
            return False
        self._catalog_request_id = None
        if requested is not None:
            self.command_error_label.setText(message or "Provider selection failed")
            self.command_error_label.show()
        return True


__all__ = ["ProviderSelectionSupport"]
