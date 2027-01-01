#!/bin/sh
# Installs SearXNG, a search program that runs on this computer, for Hermit's
# web search. Hermit asks you before every search; SearXNG then passes the
# words on to public search engines.
#
#   sh packaging/searxng.sh          install and start it, on 127.0.0.1:8888
#   sh packaging/searxng.sh remove   stop and delete it
#
# It goes into ~/.local/share/searxng, for your user only, with a service that
# starts when you log in. No sudo.
set -eu

# The version this was tried with. Search sites change and engines break: to
# take the newest, run  SEARXNG_VERSION=master sh packaging/searxng.sh
version=${SEARXNG_VERSION:-66aa12c6f5fa1a76d4be1918c6c1cd296f18a749}
dir=${XDG_DATA_HOME:-$HOME/.local/share}/searxng
unit=${XDG_CONFIG_HOME:-$HOME/.config}/systemd/user/hermit-search.service

if [ "${1:-}" = remove ]; then
    systemctl --user disable --now hermit-search 2>/dev/null || true
    rm -f "$unit"
    systemctl --user daemon-reload 2>/dev/null || true
    rm -rf "$dir"
    echo "Removed."
    exit 0
fi

if ! command -v git >/dev/null || ! python3 -c 'import venv, ensurepip' 2>/dev/null; then
    echo "First run: sudo apt install python3-venv git" >&2
    exit 1
fi

mkdir -p "$dir/src"
[ -d "$dir/src/.git" ] || git -C "$dir/src" init -q
git -C "$dir/src" fetch -q --depth 1 https://github.com/searxng/searxng "$version"
git -C "$dir/src" checkout -q --force FETCH_HEAD

python3 -m venv "$dir/venv"
"$dir/venv/bin/pip" install -q --upgrade pip
"$dir/venv/bin/pip" install -q -r "$dir/src/requirements.txt"

# Written once; edit it as you like. Two things are left out because they would
# make SearXNG contact other servers by itself when it starts: the "radio
# browser" engine, and the "tracker_url_remover" plugin, which has to be missing
# from the list (marking it inactive still starts it).
if [ ! -f "$dir/settings.yml" ]; then
    secret=$(python3 -c 'import secrets; print(secrets.token_hex(32))')
    (umask 077 && cat > "$dir/settings.yml" <<SETTINGS
use_default_settings:
  engines:
    remove:
      - radio browser
general:
  instance_name: "Hermit search"
server:
  bind_address: "127.0.0.1"
  port: 8888
  secret_key: "$secret"
  limiter: false
  image_proxy: false
  public_instance: false
search:
  autocomplete: ""
  formats:
    - html
    - json
plugins:
  searx.plugins.calculator.SXNGPlugin:
    active: true
  searx.plugins.infinite_scroll.SXNGPlugin:
    active: false
  searx.plugins.hash_plugin.SXNGPlugin:
    active: true
  searx.plugins.self_info.SXNGPlugin:
    active: true
  searx.plugins.unit_converter.SXNGPlugin:
    active: true
  searx.plugins.ahmia_filter.SXNGPlugin:
    active: true
  searx.plugins.hostnames.SXNGPlugin:
    active: true
  searx.plugins.time_zone.SXNGPlugin:
    active: true
  searx.plugins.oa_doi_rewrite.SXNGPlugin:
    active: false
  searx.plugins.tor_check.SXNGPlugin:
    active: false
SETTINGS
    )
fi

mkdir -p "$(dirname "$unit")"
cat > "$unit" <<UNIT
[Unit]
Description=SearXNG, web search for Hermit

[Service]
Environment="SEARXNG_SETTINGS_PATH=$dir/settings.yml" "PYTHONPATH=$dir/src"
ExecStart="$dir/venv/bin/python" -m searx.webapp
WorkingDirectory=$dir
NoNewPrivileges=true
Restart=on-failure

[Install]
WantedBy=default.target
UNIT

if systemctl --user daemon-reload 2>/dev/null; then
    systemctl --user enable -q hermit-search
    systemctl --user restart hermit-search
else
    echo "No user services here. Start it with:"
    echo "  SEARXNG_SETTINGS_PATH=$dir/settings.yml PYTHONPATH=$dir/src $dir/venv/bin/python -m searx.webapp"
    exit 0
fi

for _ in $(seq 30); do
    if python3 -c 'import urllib.request as u; u.urlopen("http://127.0.0.1:8888/healthz", timeout=2)' 2>/dev/null; then
        echo "Search is running. Hermit will offer it from your next message."
        exit 0
    fi
    sleep 1
done
echo "It didn't start. See: journalctl --user -u hermit-search" >&2
exit 1
