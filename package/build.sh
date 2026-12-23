#!/bin/bash
NAME=nelly VERSION=0.1.0 REVISION=1
SUMMARY="A Mastodon client"
DESCRIPTION="Read and write posts on Mastodon. Follow people on any server, \
see replies as they arrive, and post pictures with descriptions."
LICENSE="MIT" COPYRIGHT="2026 Sente"
HOMEPAGE="https://github.com/sente-os/nelly https://getsente.io"
. "$(dirname "$0")/../lib.sh"

# Run from sente-os/packages, which has lib.sh: this folder is its
# packages/nelly, and this repository its src/nelly.
ocaml_program bin/nelly.exe apps/Nelly Nelly.rdef Icon.rdef

# What runs while Nelly is closed: its server, the item in Deskbar's tray it
# adds, an add-on Deskbar loads, and the job that starts it at login.
ocaml_program bin/nelly_server.exe bin/nelly_server Server.rdef
cxx_addon "data/Nelly/Deskbar item" \
	"-DITEM_CLASS=NellyItem${VERSION//./_}_$REVISION" NellyDeskbar.cpp -lbe
mkdir -p "$STAGE$PREFIX/data/user_launch"
cp "$REPO/packages/$NAME/nelly.launch" "$STAGE$PREFIX/data/user_launch/nelly"

deskbar_menu Nelly
create_package
