Name:           zara
Version:        %{zara_version}
Release:        1%{?dist}
Summary:        Hybrid Python/Prolog voice assistant
License:        MIT
URL:            https://github.com/lost-rob0t/zara
ExclusiveArch:  x86_64
# pyswip needs a system SWI-Prolog. Fedora resolves the rich dependency
# to swi-prolog (9.2.x); `pl` remains the fallback for EL/openSUSE
# derivatives that name it differently.
Requires:       (swi-prolog or pl)

# The payload vendors prebuilt binaries (python-build-standalone carries a
# build-prefix RPATH inside its bundled libtcl); the distro rpath gate is
# meaningless for a self-contained /opt tree. Shebang mangling and
# byte-compilation likewise must not rewrite the vendored interpreter.
%undefine __brp_check_rpaths
%undefine __brp_mangle_shebangs
%undefine __brp_python_bytecompile
%undefine source_date_epoch_from_changelog

# The vendored tree carries its own shared libraries (PySide6's Qt, torch,
# onnxruntime); rpm's automatic dependency generator must not turn their
# SONAMEs into distro Requires/Provides.
%global __requires_exclude_from ^/opt/zara/.*$
%global __provides_exclude_from ^/opt/zara/.*$

%description
Zara is a local-first voice agent: a Python runtime with a SWI-Prolog
knowledge base, wake-word listening, dictation, desktop chat, and an
MCP-capable agent mode.

This package installs the self-contained runtime under /opt/zara with
console-script launchers in /usr/bin. SWI-Prolog comes from the distro
archive; everything else (Python interpreter, dependency tree, Prolog
knowledge base) ships inside the package.

%prep

%build

%install
mkdir -p %{buildroot}/opt/zara %{buildroot}%{_bindir} %{buildroot}%{_licensedir}/zara
cp -a %{zara_payload}/. %{buildroot}/opt/zara/
for launcher in %{buildroot}/opt/zara/bin/*; do
    ln -s /opt/zara/bin/"$(basename "$launcher")" %{buildroot}%{_bindir}/"$(basename "$launcher")"
done
install -m 0644 /src/LICENSE %{buildroot}%{_licensedir}/zara/LICENSE

%files
/opt/zara
%{_bindir}/zara
%{_bindir}/zara-agent
%{_bindir}/zara-console
%{_bindir}/zara-desktop
%{_bindir}/zara-dictate
%{_bindir}/zara-health
%{_bindir}/zara-org
%{_bindir}/zara-org-editor
%{_bindir}/zara-org-notebook
%{_bindir}/zara-org-sync
%{_bindir}/zara-org-todo
%{_bindir}/zara-pets
%{_bindir}/zara-server
%{_bindir}/zara-wake
%{_licensedir}/zara/LICENSE

%changelog
