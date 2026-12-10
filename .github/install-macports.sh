#!/usr/bin/env bash
set -euo pipefail

# Use the official installer for the runner's macOS release on either architecture.
version=2.12.7
macos=$(sw_vers -productVersion)
echo "Installing MacPorts $version on macOS $macos ($(uname -m))"
gh release download "v$version" --repo macports/macports-base \
    --pattern "MacPorts-$version-${macos%%.*}-*.pkg" --output "$RUNNER_TEMP/MacPorts.pkg"
sudo installer -pkg "$RUNNER_TEMP/MacPorts.pkg" -target /

export PATH="/opt/local/bin:/opt/local/sbin:$PATH"
echo /opt/local/bin >> "$GITHUB_PATH"
port version
# Fail on missing archives so CI reports which dependency would start a source build.
sudo /opt/local/bin/port -N -b install pandoc ccache coreutils pkgconfig eigen3 cairo zstd jemalloc R findutils file

echo 'PKG_CONFIG_LIBDIR=/opt/local/lib/pkgconfig:/opt/local/share/pkgconfig' >> "$GITHUB_ENV"
echo 'CMAKE_PREFIX_PATH=/opt/local' >> "$GITHUB_ENV"
# MacPorts supplies only a shared fmt and its CLI11 is older than the required version.
echo 'ARGS=--force-fallback-for=fmt,cli11' >> "$GITHUB_ENV"

# jemalloc's port installs the library without COPYING. Bundle the matching upstream license.
jemalloc_version=$(port -q info --version jemalloc)
curl --fail --show-error --location --retry 3 \
    "https://raw.githubusercontent.com/jemalloc/jemalloc/$jemalloc_version/COPYING" \
    --output "$RUNNER_TEMP/jemalloc-COPYING"
