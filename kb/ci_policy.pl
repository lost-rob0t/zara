% CI gate policy knowledge base (Forgejo run 497).
%
% Declarative facts only: which repository surfaces exist and which CI
% gates a change to each surface requires. Planning logic lives in
% modules/ci_planner.pl (pure; this KB is the single authority on gate
% selection). The ci.yml plan job consults the planner through the swipl
% CLI and gates every other job on its outputs; tiering (what runs on PRs
% vs master merges) stays a workflow if-condition concern.
%
% Provenance: run 497 (PR 419, head db4b3a39, 2026-12-08) spent the whole
% zara-gate lock slot on a KB-only commit: +10 lines in
% .prolog/kb/agent_tool_domains.pl re-ran fast-gates, all six pytest
% shards and the security-script battery. Agents already run the full
% battery pre-push (hook), so per-change CI only needs the gates the
% changed surface can actually break.

:- module(kb_ci_policy, [
    ci_domain_file/2,
    ci_domain_prefix/2,
    ci_domain_ext/2,
    ci_gate/2
]).

:- discontiguous ci_domain_file/2.
:- discontiguous ci_domain_prefix/2.
:- discontiguous ci_domain_ext/2.
:- discontiguous ci_gate/2.

% --- Surface domains: exact repository files ---------------------------------
% Root files whose shape does not carry the domain (everything under a
% directory is classified by prefix below).
ci_domain_file('flake.nix', packaging).
ci_domain_file('flake.lock', packaging).
ci_domain_file('setup.py', packaging).
ci_domain_file('MANIFEST.in', packaging).
ci_domain_file('version.properties', packaging).
ci_domain_file('main.pl', prolog_runtime).
ci_domain_file('server_main.pl', prolog_runtime).
ci_domain_file('README.org', docs).
ci_domain_file('CHANGELOG.md', docs).
ci_domain_file('DESIGN.md', docs).
ci_domain_file('PRODUCT.md', docs).
ci_domain_file('AGENTS.md', docs).
ci_domain_file('LICENSE', docs).

% --- Surface domains: path prefixes ------------------------------------------
ci_domain_prefix('zara/', python_runtime).
ci_domain_prefix('t/', python_tests).
ci_domain_prefix('modules/', prolog_runtime).
ci_domain_prefix('kb/', prolog_kb).
ci_domain_prefix('.prolog/', prolog_memory).
ci_domain_prefix('.zara/', zara_config).
ci_domain_prefix('skills/', zara_config).
ci_domain_prefix('scripts/', tooling).
ci_domain_prefix('android/', android).
ci_domain_prefix('.github/', ci_infra).
ci_domain_prefix('wiki/', docs).
ci_domain_prefix('docs/', docs).
ci_domain_prefix('rage/', docs).
ci_domain_prefix('roam/', docs).
ci_domain_prefix('planning/', docs).
ci_domain_prefix('emacs/', docs).
ci_domain_prefix('contracts/', ci_infra).

% --- Surface domains: extensions (root-level strays) -------------------------
ci_domain_ext('.pl', prolog_runtime).
ci_domain_ext('.md', docs).
ci_domain_ext('.org', docs).

% --- Gate requirements per domain --------------------------------------------
% Gates: fast_gates (scripts/test-fast.sh), prolog_gates (the bare prolog
% phase job: module load + resolver corpus + prolog/contract pytest),
% python_suite (the sharded full pytest), security_scripts (the daemon
% lifecycle battery). A gate is required when ANY changed surface's domain
% requires it. Domains without facts (docs) require no gate jobs. Surfaces
% that match no fact classify as unknown and the planner fails closed to
% every gate.
%
% KB and .prolog knowledge surfaces cannot break a python test: the prolog
% gate (module load, resolver corpus, contract tests) is their net.
% Prolog runtime logic is exercised by the resolver corpus; engine-level
% python tests re-run at merge only when python itself changed.
ci_gate(python_runtime, fast_gates).
ci_gate(python_runtime, python_suite).
ci_gate(python_runtime, security_scripts).

ci_gate(python_tests, fast_gates).
ci_gate(python_tests, python_suite).
ci_gate(python_tests, security_scripts).

ci_gate(prolog_runtime, prolog_gates).
ci_gate(prolog_kb, prolog_gates).
ci_gate(prolog_memory, prolog_gates).
ci_gate(zara_config, prolog_gates).

ci_gate(tooling, fast_gates).
ci_gate(tooling, python_suite).
ci_gate(tooling, security_scripts).

ci_gate(packaging, fast_gates).
ci_gate(packaging, python_suite).
ci_gate(packaging, security_scripts).

ci_gate(ci_infra, fast_gates).
ci_gate(ci_infra, python_suite).
ci_gate(ci_infra, security_scripts).

ci_gate(android, fast_gates).
ci_gate(android, python_suite).
