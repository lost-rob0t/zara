% Durable knowledge: desktop conversation layout resize contract.
% Provenance: operator bug report 2026-12-11 (widen-then-shrink clipped
% user messages, stray scrollbar) + Forgejo issue #518 (same wedge,
% fork-button clipping, measured offscreen at 622-646px on a 444px
% viewport); fixed on fix/desktop-resize-cutoff at 2f9972762 with
% reviewer-reproduced red-on-master (6/7 regression tests fail on
% master d8b6d9c7b, fork right edge 1198 vs viewport-14=444).

% The wedge: a hard width setter on a widget hosted inside a
% widgetResizable QScrollArea raises the scroll widget's minimum width.
% Once the viewport narrows below that minimum the container cannot
% shrink, QResizeEvent stops firing for the message rows, the stale-wide
% widget clips outside the viewport, and the scroll area's horizontal
% AsNeeded scrollbar appears. Symptom pair: "messages cut off after
% shrink" + "scrollbar shows up".
desktop_chat_layout_wedge_pattern(
    'setFixedWidth on a row widget inside a widgetResizable QScrollArea wedges the container minimum width; narrower viewports then stop delivering resize events and clip the stale-wide widget behind a horizontal scrollbar').

% The contract that replaced it: preferred width through sizeHint,
% zero-width minimumSizeHint, maximum-only caps, viewport-derived fit.
desktop_chat_layout_width_contract(
    'MessageWidget bubble and reply_actions carry their desired width as a _BubbleFrame sizeHint preferred width with minimumSizeHint width 0 and only setMaximumWidth caps; _fit_bubble_width clamps available to the nearest ancestor QScrollArea viewport width and re-runs on every resize').

% Message bodies never scroll and never clamp: the conversation viewport
% is the only scroller (vertical-only); composer input keeps its own
% internal scrolling above 200px by design.
desktop_chat_body_contract(
    '_MessageBody and _CodeBody always grow to document height: all scrollbar policies AlwaysOff, no height clamp, document textWidth set only when it differs from the viewport width so the fit loop terminates').

% Where the contract is enforced.
desktop_chat_layout_regression_gate(
    'nix develop -c pytest -q t/test_message_body_refit.py t/test_copilot_layout.py').

% The same contract was applied to every MessageWidget host:
% windows/chat.py and windows/quick.py (shared by windows/copilot.py)
% both set their conversation scroll area horizontal policy AlwaysOff.
desktop_chat_layout_hosts([windows_chat, windows_quick, windows_copilot]).
