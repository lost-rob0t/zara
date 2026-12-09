% Kiban triage board — PR #424 review fixes, verified 2026-12-09.
% Worktree feat/kiban-triage; gate t/test_kiban_board.py green at f8052298.

kiban_semantics(move_replay,
    kiban_current_card_4_effective_view,
    'authored kiban_card/4 replayed through append-only kiban_move/5: latest record wins the column, displaced cards rank after the target column authored ranks (move count, then issue number), a move back home restores the authored rank').
kiban_invariant(append_only, moves_never_rewrite_cards, kiban_move_5_records).
kiban_invariant(effective_view, kiban_order_and_select_next_and_render_and_tools_read_kiban_current_card, never_raw_kiban_card).
kiban_constraint(within_column_rerank, not_expressible_as_move, reviewed_git_edit_of_authored_card_block).
kiban_compatibility(initial_417_418_moves, annotate_cards_already_authored_in_p1, board_md_byte_identical).
kiban_namespacing(mirror_predicate, kiban_issue_4, forgejo_issue_2_belongs_to_planning_backlog.pl_migrated_id_mapping).
kiban_authority_split(forgejo_tracker, source_of_truth).
kiban_authority_split(planning_backlog_pl, executable_work_queue_mirror).
kiban_authority_split(kiban_mirror_issues_pl, triage_board_state_only).
kiban_approval(kiban_init, zara_requires_approval_true, writes_or_force_overwrites_board_pl).
kiban_approval(kiban_next_kiban_status, unmarked, read_only).
kiban_approval_pattern(metadata_only, no_tool_approval_config_entry_needed, registry_reads_tool_metadata_directly).
kiban_gate(focused, 'nix develop -c pytest t/test_kiban_board.py -q').
kiban_gate(full, 'nix develop -c bash scripts/test-all.sh').
kiban_symptom(move_record_ignored, selection_and_render_unchanged_after_kiban_move, consumers_read_authored_cards_instead_of_kiban_current_card).
