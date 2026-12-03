#!/bin/sh
# fetch-fpc.sh -- a released host Free Pascal (FPC_VERSION, default 3.2.2)
# for the build host's architecture, into /opt/fpc; the images that need
# one in a build stage run it (Dockerfile.pascal, to build FPC for
# SLOW-32; Dockerfile.p7, to seed p7).  Stable aliases
# /opt/fpc/bin/ppc-host and /opt/fpc/units/host let the steps after it
# stay arch-agnostic.  Needs wget and tar.
#
# Fetched from FPC's own server, not SourceForge. On 2026-10-01 SourceForge
# stopped serving the file at all: .../files/.../download answered 302 to a
# "#!" client-routing URL and then 200 with 859 bytes of text/html, while
# downloads.sourceforge.net and the netix/phoenixnap mirrors returned empty
# bodies or 301s to HTML. `wget -q` exits 0 on a web page, so both arches
# failed three commands later with "tar: This does not look like a tar
# archive" -- a confusing way to be told the download was wrong.
#
# This changes only WHO SERVES the release tarball; it pins nothing less.
# FPC_VERSION selects the release.  `tar tf` before extracting is the
# guard that was missing: it fails here, loudly, if the bytes are not an
# archive, whoever served them.
set -eu
FPC_VERSION="${FPC_VERSION:-3.2.2}"
case "$(uname -m)" in
    x86_64)  FPC_ARCH=x86_64;  FPC_PPC=ppcx64 ;;
    aarch64) FPC_ARCH=aarch64; FPC_PPC=ppca64 ;;
    *) echo "Unsupported host arch for FPC bootstrap: $(uname -m)" >&2; exit 1 ;;
esac
W="$(mktemp -d)"
cd "$W"
wget -q "https://downloads.freepascal.org/fpc/dist/${FPC_VERSION}/${FPC_ARCH}-linux/fpc-${FPC_VERSION}.${FPC_ARCH}-linux.tar" -O fpc-host.tar
tar tf fpc-host.tar >/dev/null 2>&1 || {
    echo "fpc-host.tar is not a tar archive -- the download served something else:" >&2
    head -c 200 fpc-host.tar >&2; echo >&2; exit 1; }
tar xf fpc-host.tar
cd "fpc-${FPC_VERSION}.${FPC_ARCH}-linux"
tar xf "binary.${FPC_ARCH}-linux.tar"
tar xzf "base.${FPC_ARCH}-linux.tar.gz"
mkdir -p /opt/fpc/bin /opt/fpc/units
cp "lib/fpc/${FPC_VERSION}/${FPC_PPC}" /opt/fpc/bin/
chmod +x "/opt/fpc/bin/${FPC_PPC}"
ln -sf "/opt/fpc/bin/${FPC_PPC}" /opt/fpc/bin/ppc-host
cp -r "lib/fpc/${FPC_VERSION}/units/${FPC_ARCH}-linux" /opt/fpc/units/
ln -sf "/opt/fpc/units/${FPC_ARCH}-linux" /opt/fpc/units/host
cd /
rm -rf "${W:?}"
