#!/bin/sh
# Builds dist/Hermit-x86_64.AppImage from build/hermit. Run it with `make appimage`.
#
# GTK 3 and libsecret are taken from the system (Ubuntu desktop has both), so your input
# method and desktop look keep working. Only libraries that might be missing
# are bundled.
#
# The first run downloads two files from the official AppImage project on
# GitHub and checks them against the pinned checksums below.
set -eu
cd "$(dirname "$0")/.."

fetch() {  # url sha256 destination
    [ -f "$3" ] || curl -fsSL -o "$3" "$1"
    echo "$2  $3" | sha256sum -c --quiet -
}

mkdir -p build/tools dist
fetch https://github.com/AppImage/appimagetool/releases/download/1.9.1/appimagetool-x86_64.AppImage \
    ed4ce84f0d9caff66f50bcca6ff6f35aae54ce8135408b3fa33abfc3cb384eb0 build/tools/appimagetool
fetch https://github.com/AppImage/type2-runtime/releases/download/20251108/runtime-x86_64 \
    2fca8b443c92510f1483a883f60061ad09b46b978b2631c807cd873a47ec260d build/tools/runtime
chmod +x build/tools/appimagetool

app=build/Hermit.AppDir
rm -rf "$app"
mkdir -p "$app/usr/bin" "$app/usr/lib" "$app/usr/share/doc/hermit"
cp build/hermit "$app/usr/bin/"
cp LICENSE "$app/usr/share/doc/hermit/"

# its version differs between Ubuntu releases
cmark=$(ldd build/hermit | sed -n 's/^[[:space:]]*libcmark-gfm\.so\.\([^ ]*\) .*/\1/p')
for pair in libgmp.so.10:libgmp10 libffi.so.8:libffi8 libgirepository-1.0.so.1:libgirepository-1.0-1 \
    "libcmark-gfm.so.$cmark:libcmark-gfm$cmark" \
    "libcmark-gfm-extensions.so.$cmark:libcmark-gfm-extensions$cmark"; do
    lib=${pair%:*} pkg=${pair#*:}
    path=$(ldd build/hermit | awk -v lib="$lib" '$1 == lib { print $3 }')
    [ -n "$path" ] || { echo "cannot find $lib" >&2; exit 1; }
    cp -L "$path" "$app/usr/lib/$lib"
    cp "/usr/share/doc/$pkg/copyright" "$app/usr/share/doc/hermit/$pkg.copyright"
done

cp packaging/hermit.desktop packaging/hermit.svg "$app/"
# A script rather than a symlink, so the process and window are named "hermit".
cat > "$app/AppRun" <<'APPRUN'
#!/bin/sh
exec "$(dirname "$(readlink -f "$0")")/usr/bin/hermit" "$@"
APPRUN
chmod +x "$app/AppRun"

ARCH=x86_64 build/tools/appimagetool --appimage-extract-and-run --no-appstream \
    --runtime-file build/tools/runtime "$app" dist/Hermit-x86_64.AppImage
