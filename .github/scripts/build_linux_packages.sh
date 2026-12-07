#!/usr/bin/env bash
# Build the Linux packages for Beat Link Trigger, each with a bundled Java runtime.
#
# Usage: build_linux_packages.sh [appimage] [deb] [rpm]   (all three when no arguments)
#
# Expects the überjar at Input/beat-link-trigger.jar, and these environment variables:
#   app_version       numeric version for the package managers, e.g. 8.1.0
#   app_release       package release number, e.g. 1
#   artifact_version  version used in the output file names, e.g. 8.1.0-nonspaced1
#   blt_description, blt_copyright, blt_vendor, blt_java_modules, blt_about_url
#   blt_packager, blt_maintainer   who builds the .deb/.rpm, and their email
# The finished packages, a copy of the überjar and SHA256SUMS are written to dist/.

set -euo pipefail

: "${app_version:?}" "${app_release:?}" "${artifact_version:?}"
: "${blt_description:?}" "${blt_copyright:?}" "${blt_vendor:?}" "${blt_java_modules:?}"
: "${blt_packager:?}" "${blt_maintainer:?}" "${blt_about_url:?}"

types=("$@")
[ ${#types[@]} -eq 0 ] && types=(appimage deb rpm)

pkg=beat-link-trigger
res=.github/resources
appimagetool_url=https://github.com/AppImage/appimagetool/releases/download/1.9.1/appimagetool-x86_64.AppImage
appimagetool_sha256=ed4ce84f0d9caff66f50bcca6ff6f35aae54ce8135408b3fa33abfc3cb384eb0

rm -rf build dist
mkdir -p build dist

# One application image (native launcher plus a jlinked runtime) that every package wraps.
# Same module list and JVM options as upstream's Windows installer.
jpackage --type app-image --dest build --name "$pkg" \
         --input Input --main-jar beat-link-trigger.jar \
         --add-modules "$blt_java_modules" \
         --java-options -Djava.net.preferIPv4Stack=true --java-options -XX:+UseZGC \
         --icon "$res/BeatLink.png" \
         --description "$blt_description" --copyright "$blt_copyright" --vendor "$blt_vendor" \
         --app-version "$app_version"

installer_args=(--app-image "build/$pkg" --name "$pkg" --dest build
                --app-version "$app_version" --linux-app-release "$app_release"
                --description "$blt_description" --copyright "$blt_copyright" --vendor "$blt_packager"
                --resource-dir "$res/linux" --icon "$res/BeatLink.png"
                --linux-package-name "$pkg" --linux-shortcut --linux-menu-group "AudioVideo;Audio;"
                --license-file LICENSE --about-url "$blt_about_url")

build_deb() {
    jpackage --type deb "${installer_args[@]}" \
             --linux-deb-maintainer "$blt_maintainer" --linux-app-category sound
    mv build/*.deb "dist/${pkg}_${artifact_version}_amd64.deb"
}

build_rpm() {
    jpackage --type rpm "${installer_args[@]}" \
             --linux-rpm-license-type EPL-2.0 --linux-app-category "Applications/Multimedia"
    mv build/*.rpm "dist/${pkg}-${artifact_version}.x86_64.rpm"
}

build_appimage() {
    local appdir=build/AppDir
    mkdir -p "$appdir/usr/lib"
    cp -a "build/$pkg" "$appdir/usr/lib/$pkg"

    cat > "$appdir/AppRun" <<'EOF'
#!/bin/sh
HERE="$(dirname "$(readlink -f "$0")")"
exec "$HERE/usr/lib/beat-link-trigger/bin/beat-link-trigger" "$@"
EOF
    chmod +x "$appdir/AppRun"

    sed -e "s|APPLICATION_DESCRIPTION|$blt_description|" \
        -e "s|APPLICATION_LAUNCHER|$pkg|" \
        -e "s|APPLICATION_ICON|$pkg|" \
        -e "s|DEPLOY_BUNDLE_CATEGORY|AudioVideo;Audio;|" \
        "$res/linux/$pkg.desktop" > "$appdir/$pkg.desktop"
    cp "$res/BeatLink.png" "$appdir/$pkg.png"
    ln -s "$pkg.png" "$appdir/.DirIcon"

    local tool=build/appimagetool
    curl -fsSL -o "$tool" "$appimagetool_url"
    echo "$appimagetool_sha256  $tool" | sha256sum -c -
    chmod +x "$tool"

    # Extract-and-run avoids needing FUSE on the build machine.
    APPIMAGE_EXTRACT_AND_RUN=1 ARCH=x86_64 "$tool" --no-appstream "$appdir" \
        "dist/Beat-Link-Trigger-${artifact_version}-x86_64.AppImage"
}

for t in "${types[@]}"; do
    case "$t" in
        appimage) build_appimage ;;
        deb)      build_deb ;;
        rpm)      build_rpm ;;
        *) echo "Unknown package type: $t" >&2; exit 1 ;;
    esac
done

cp Input/beat-link-trigger.jar "dist/${pkg}-${artifact_version}.jar"
(cd dist && sha256sum -- * > SHA256SUMS)
ls -l dist
