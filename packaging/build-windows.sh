#!/bin/sh
# Puts hermit.exe and everything it needs into dist/Hermit. Run in an MSYS2
# CLANG64 shell: sh packaging/build-windows.sh path/to/hermit.exe
set -eu
exe=$(cygpath -u "$1")
cd "$(dirname "$0")/.."
root=/clang64
out=dist/Hermit
rm -rf "$out"
mkdir -p "$out/share/glib-2.0" "$out/share/icons" "$out/share/licenses" "$out/lib" "$out/etc/gtk-3.0"
cp "$exe" "$out/hermit.exe"

# What GTK reads while running
cp -r "$root/share/glib-2.0/schemas" "$out/share/glib-2.0/"
cp -r "$root/share/icons/Adwaita" "$root/share/icons/hicolor" "$out/share/icons/"
cp -r "$root/lib/gdk-pixbuf-2.0" "$out/lib/"
find "$out/lib" -name '*.a' -delete
cp packaging/windows-settings.ini "$out/etc/gtk-3.0/settings.ini"

# The libraries of the program and of the image loaders, and theirs in turn,
# read from each file's import table. Whatever isn't Windows' own must come from
# MSYS2; anything found in neither place stops the build.
system=$(cygpath -S)
: > dist/dlls.txt
pending="$out/hermit.exe $(find "$out/lib" -name '*.dll')"
while [ -n "$pending" ]; do
    found=
    for file in $pending; do
        for name in $(objdump -p "$file" | awk '/DLL Name:/ { print $3 }'); do
            [ -f "$out/$name" ] && continue
            if [ -f "$root/bin/$name" ]; then
                cp "$root/bin/$name" "$out/$name"
                echo "$root/bin/$name" >> dist/dlls.txt
                found="$found $out/$name"
            elif [ -f "$system/$name" ] || [ "${name#api-ms-win-}" != "$name" ]; then
                :
            else
                echo "::error::$name, needed by ${file#$out/}, was not found" >&2
                exit 1
            fi
        done
    done
    pending=$found
done

# Their licences, and ours
cp LICENSE "$out/share/licenses/hermit-LICENSE"
for package in $( (cat dist/dlls.txt; echo "$root/share/icons/Adwaita/index.theme") | xargs pacman -Qoq | sort -u); do
    pacman -Qlq "$package" | grep '/share/licenses/.*[^/]$' | while read -r file; do
        name=${package#mingw-w64-clang-x86_64-}
        mkdir -p "$out/share/licenses/$name"
        cp "$file" "$out/share/licenses/$name/"
    done
done
echo "$(wc -l < dist/dlls.txt) libraries; $(du -sh "$out" | cut -f1) in $out"
