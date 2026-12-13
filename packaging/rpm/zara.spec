Name:           zara
Version:        %{zara_version}
Release:        1%{?dist}
Summary:        Hybrid Python/Prolog voice assistant
License:        MIT
URL:            https://github.com/lost-rob0t/zara
ExclusiveArch:  x86_64
# pyswip needs a system SWI-Prolog; Fedora names the package `pl`, while
# EL/openSUSE derivatives call it swi-prolog.
Requires:       (swi-prolog or pl)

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
