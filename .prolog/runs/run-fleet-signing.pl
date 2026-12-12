% Run journal — fleet signing split (rage/566-release-signing-split.org).
% Append/update; durable knowledge graduates into .prolog/kb/.

done(gradle_release_signing, '4074058ce', 't/test_android_signing_split.py slice-1 contracts green (5/5) at 4074058ce; signer checker pins release 154cfbf2... + debug 4dd2af2a... per channel').
done(release_and_rolling_gate_phases, '4074058ce', 'memory contract 23-phase parse green; release+rolling fleets guarded hydra-only with per-fleet daemon sizing; CI skip notices pinned').
done(dist_two_channels, '4074058ce', 'dist script + flake provisioning contracts green; live spot proof: release APK ai.zara.app/10/0.5.2 signed by release key, rolling APK ai.zara.app.debug/10 signed by debug key, cross-sign + unknown channel reject fail-closed').
done(fleet_identity_suffix_plumbing, '7d9e10dce', 'suffix plumbing contracts green (applicationId/label/placeholders/FleetIdentity) across 14 modules; gradle :app/:llm-serve/:org-storage/:org-app JVM suites green at the worktree').
done(variant_aware_watch_and_localai, '602ecf505', 'FleetIdentity consumers compile in both app and llm-serve (generated source); WearApkRepository fleet-matched hub URLs pinned by t/test_android_signing_split.py (green 16/16 at 602ecf505)').
done(updater_channels_variant_gating, '602ecf505', 'UpdateSecurityTest + UpdateCatalogTest + UpdateManagerContractTest green: StarIntel-only hosts, aggregate-manifest parser with sidecar checksum fetch, installableChannels() variant gating, channels rendered from UpdateState').
done(docs_version_bump, '602ecf505', 'version.properties 0.5.2/10 promoted (test_version_context + t/test_org_product_version_context.py green); CHANGELOG Unreleased entry; wiki channels/security/watch pages + release skill + release.yml notes updated; hydra distribution contract green').
done(infra_publisher_two_channel_retention, 'infra 03ed0d0 (starintel-labs/starintel-infra, PR #348)', 'tests/test_zara_mirror_retention.py 11/11 + hub_index 8/8 + public_view 17/17 + fdroid jar unit + zara-mirror-regression.sh green at the infra worktree; retention suite registered in the zara-mirror-publisher-unit check').
done(infra_deploy_release_keystore, 'infra 03ed0d0 (PR #348)', 'deploy entrypoint requires + installs zara/zara-android-release.{keystore.env} to source-build 0440 nixbld (regression-pinned); keystore material already provisioned manually on the host before the deploy').
todo(open, full_signing_battery, slice_5).
todo(open, release_052_cut, slice_5).

% ---- observations -------------------------------------------------------------

observation('2026-12-12T13:15Z', key_provisioning,
    'release keystore minted: PKCS12 RSA-4096, 30y, alias zara-release, cert sha256 154cfbf2f3dbea1c370b059794141e53a717c1791fab10d22de38b7b30a05ac8; deployed to source-build /var/lib/zara-android/{zara-android-release.keystore,zara-android-release.env} 0440 group nixbld beside the debug keystore').

observation('2026-12-12T13:20Z', live_fdroid_state,
    'fdroid index-v2: 13 fleet apps at 0.5.1/versionCode 9 only, preferredSigner 4dd2af2a...; apk/stable carries only 0.5.1 (0.5.0 wiped by promotion); publisher fdroid_channel unlinks all repo/*.apk each cycle; assemble wipes older stable versions').

observation('2026-12-12T13:25Z', live_updater_state,
    'AndroidUpdateManager reads api.github.com lost-rob0t releases (no APK assets since hydra handover) and UpdateCatalog.master requires phone_apk/phone_sha256 keys absent from the hub zara-latest.manifest.txt; WearApkRepository points at the stale GitHub android-latest release; both channels are effectively dead → release-page manual installs are the user path').

observation('2026-12-12T13:30Z', fdroidserver_cache_semantics,
    'fdroidserver 2.4.3 process_apks: cached entry reused iff size matches AND file mtime < apkcache.json mtime; hash mismatch (restored 0.5.0 bytes) forces a rescan — retention + restore needs no cache surgery').

observation('2026-12-12T13:35Z', adversarial_fixes,
    'review raised two must-fix identity collisions adopted into the design: (1) release + debug phone packages both declaring ai.zara.app.permission.LOCAL_AI — permission name is now fleet-suffixed; (2) org sync-home provider authority collision on coexisting variants — authority is fleet-suffixed with SAF fallback degradation').

observation('2026-12-12T13:40Z', board_sync,
    'mirror refreshed (286→287 issues), #565 carded triage 50, #566 opened + carded triage 51; t/test_kiban_board.py 24/24 green at the working tree').

observation('2026-12-12T14:05Z', release_fleet_spot_proof,
    'live at the worktree: gradle :app:assembleRelease (with ZARA_ANDROID_RELEASE_KEYSTORE + password env) -> app-release.apk badging ai.zara.app/10/0.5.2, signer digest 154cfbf2f3dbea1c370b059794141e53a717c1791fab10d22de38b7b30a05ac8 == release pin; suffixed assembleDebug (.debug) -> ai.zara.app.debug/10/0.5.2 signer 4dd2af2a... == debug pin; check-android-apk-signer release/debug both match, cross-sign + unknown channel fail closed')

observation('2026-12-12T14:10Z', digest_transcription_defect,
    'the release cert pin was initially transcribed missing a 0 (keytool shows ...30:A0:5A:C8 = ...30a05ac8); the apksigner-verified actual digest exposed it and every pin (scripts, tests, rage log, ledger) was corrected globally - pins must be copied from keytool output, never retyped')

observation('2026-12-12T14:15Z', fragment_lintvital_defect,
    'first release-variant build ever assembled: lintVitalRelease rejected registerForActivityResult usage against transitive fragment 1.1.0; fixed with explicit androidx.fragment:fragment-ktx 1.6.2; debug builds never run lintVital so this stayed latent')

observation('2026-12-12T14:20Z', web_host_ops,
    'stable-channel seeded on web: 0.5.0 restored from gen-20261212T020106Z + 0.5.1 from the served tree (digests verified); 34 old generations pruned, disk 98%->40%; infra PR #348 opened for the publisher changes; deploy sequencing: infra merges+deploys before zara next master eval consumes the new dist layout')

observation('2026-12-12T14:45Z', cdn_throughput_ops,
    'operator reported ~500 KB/s fdroid downloads; measured warm edge ~20 MiB/s vs cold origin pulls 1.5-4.5 MiB/s (home uplink); enabled zone Tiered Cache (argo/tiered_caching=on) + Smart Topology (tiered_cache_smart_topology_enable=on) via the operator CF token, both verified live; cold POPs now resolve via the upper tier')

observation('2026-12-12T14:55Z', fdroid_hash_mismatch_incident,
    'operator phone: fdroid downloads fail "IOException Hash not matching"; root cause verified on web: 06:00 master publish re-ran the fdroid channel with MASTER dist bytes (phone APK differs via SOURCE_SHA, same size -> fdroid size+mtime cache kept stale index hash ca67be0c vs served c7de6e41); repair: release.state -> release.state.repair-bak + service restart -> channel rebuilt from release dist 9cb4a323, CDN probe of all 14 repo APKs 14/14 OK; structural fix in infra PR #348 commit 483af81 (fdroid_fleet_source stable-channel-only + verify_fdroid_index gate + 12 units + 4 pins, all suites green)')

observation('2026-12-12T16:05Z', adversarial_review_fail_then_fixes,
    'reviewer FAIL on 3 majors (infra publisher): (1) provenance gap - index-vs-repo gate passes master bytes seeded pre-incident, fixed with verify_fdroid_provenance vs channel .sha256 sidecars; (2) bootstrap gated on mutable channel state - now gated on releases never having existed, lost channel fails closed; (3) wiped metadata + --delete-unknown deletes retained APKs - metadata now unions all version dirs + provenance gate catches deletion; also fixed slash-prefixed index-v2 names (pathlib escape, found vs live data), v1-jar cross-check, atomic channel merge, publish_latest no-op state marking, pointer shape check, vacuous test assert, 63-char digest in this journal; infra commit 4dfec64, retention suite 38/38')

observation('2026-12-12T16:40Z', reviewer_pass_and_followups,
    'reviewer PASS on the fixed infra machinery (session re-verdict, evidence: 63/63 discover + regression ok + zara suite 16/16 + journal digest byte-check); new minors N-1 (.staging dirs visible to channel enumerations) and N-2 (bootstrap dist provenance vs previous-eval repo bytes) fixed same hour in infra, plus N-3: nit 9 (androidTest targetPackage=ai.zara.app not fleet-derived) is ACCEPTED-DEFERRED here: connectedAndroidTest never runs on suffixed builds (CI canonical debug build), parameterization deferred to the next androidTest slice'). 
