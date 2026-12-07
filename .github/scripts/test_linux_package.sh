#!/usr/bin/env bash
# Install-test a Beat Link Trigger package inside a fresh distro container.
# Usage (in the container): test_linux_package.sh deb|rpm, with the packages in /dist.

set -euo pipefail

type=$1
pkg=beat-link-trigger
# xdg-desktop-menu uses the first writable applications directory on the XDG data
# path, which is /usr/local/share/applications on Fedora and /usr/share on Ubuntu.
entries=("/usr/local/share/applications/$pkg-$pkg.desktop" "/usr/share/applications/$pkg-$pkg.desktop")
menu_entry() { for e in "${entries[@]}"; do [ -f "$e" ] && { echo "$e"; return 0; }; done; return 1; }

case "$type" in
    deb)
        export DEBIAN_FRONTEND=noninteractive
        apt-get update -q
        pkg_install() { apt-get install -y -q /dist/*.deb; }
        pkg_remove()  { apt-get remove -y -q "$pkg"; }
        pkg_installed() { [ "$(dpkg-query -W -f='${Status}' "$pkg" 2>/dev/null)" = "install ok installed" ]; }
        ;;
    rpm)
        pkg_install() { dnf install -y /dist/*.rpm; }
        pkg_remove()  { dnf remove -y "$pkg"; }
        pkg_installed() { rpm -q "$pkg" >/dev/null 2>&1; }
        ;;
    *) echo "Unknown package type: $type" >&2; exit 1 ;;
esac

starts() {
    JAVA_TOOL_OPTIONS=-Djava.awt.headless=true "/opt/$pkg/bin/$pkg" --help | grep "Beat Link Trigger"
}

echo "== Bare system: install, start, remove"
pkg_install
starts
pkg_remove
if pkg_installed; then echo "FAIL: package still installed after removal" >&2; exit 1; fi

echo "== Desktop menu directories present: the menu entry comes and goes with the package"
mkdir -p /usr/share/desktop-directories /etc/xdg/menus/applications-merged
pkg_install
starts
entry=$(menu_entry) || { echo "FAIL: no menu entry was installed" >&2; exit 1; }
echo "Menu entry: $entry"
grep -q '^Name=Beat Link Trigger$' "$entry"
pkg_remove
if menu_entry; then echo "FAIL: menu entry left behind after removal" >&2; exit 1; fi

echo "PASS: $type"
