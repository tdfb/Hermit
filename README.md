# Hermit

A small GTK chat window for models running on your own computer, written in
Haskell. It works with anything that offers an OpenAI-compatible API on
`127.0.0.1`, such as Ollama or LM Studio.

The layout follows Open WebUI: saved chats in a collapsible sidebar (grouped by
date, searchable, rename and delete), a model picker at the top left, and a
rounded message box. It deliberately leaves out workspaces, notes, channels,
folders, voice, attachments and Markdown rendering.

## Network behaviour

- Hermit talks to the model server on `127.0.0.1` and nothing else, until you
  click **Allow once**.
- The model can ask to read a web page. You see the full address first. The
  default answer is **Deny**, and each request needs its own yes.
- A request is a plain GET with no cookies. Redirects are not followed: the
  model has to ask again for the new address.
- Proxy environment variables are ignored.
- Replies are shown as plain text, so nothing in them loads by itself.
- All network code is in [`src/Net.hs`](src/Net.hs).

**Read the address before allowing it.** A web page can try to talk a model
into putting parts of your chat into the next address it asks for.

**Your model server is a separate program** with its own network access. Ollama
can run "cloud" models on ollama.com. Hermit hides models whose names end in
`cloud`, but the reliable fix is to turn the feature off:

```sh
sudo systemctl edit ollama      # add the two lines below, then save
# [Service]
# Environment="OLLAMA_NO_CLOUD=1"
sudo systemctl restart ollama
```

## Build

Needs Ubuntu 24.04 or newer on x86_64.

```sh
make deps       # once: compiler and libraries from Ubuntu's repositories
make appimage   # creates dist/Hermit-x86_64.AppImage
```

The first `make appimage` downloads the AppImage tool and runtime from GitHub
and verifies their checksums. `make` on its own builds just `build/hermit`.

## Install

Keep the AppImage somewhere permanent and link to it:

```sh
mkdir -p ~/Applications ~/.local/bin
cp dist/Hermit-x86_64.AppImage ~/Applications/
chmod +x ~/Applications/Hermit-x86_64.AppImage
ln -sf ~/Applications/Hermit-x86_64.AppImage ~/.local/bin/hermit
```

If `hermit` is not found afterwards, log out and in again so that
`~/.local/bin` is added to your `PATH`.

## Use

```sh
hermit          # looks for Ollama (port 11434) and LM Studio (port 1234)
hermit 8080     # or name the port of another server, such as llama-server
```

For LM Studio, start its local server first.

- Enter sends, Shift+Enter starts a new line.
- A reply you stop stays on screen but is not remembered by the model.
- A fetched page is cut to 8000 characters. If a model seems to lose track
  after reading one, raise its context length (`OLLAMA_CONTEXT_LENGTH` for
  Ollama).
- Web access needs a model that supports tool calling. Others still chat.

## Your data

Chats are saved **unencrypted** in `~/.local/share/hermit/chats`, one JSON file
each, readable only by your user. They include the text of any pages the model
fetched. Deleting a chat in the sidebar deletes its file. The only other thing
Hermit writes is the theme choice, in `~/.config/hermit/theme`.

## Themes

System (follows your desktop), Dracula, and Julia (Monokai colours, from VS
Code's theme file). Pick one at the bottom of the sidebar.

## Code

| File | Contents |
| --- | --- |
| `src/Net.hs` | every network connection |
| `src/Agent.hs` | the tool loop and permission check |
| `src/Store.hs` | saved chats |
| `src/Main.hs` | the window |
| `src/Widgets.hs` | dialogs and GTK helpers |
| `src/Theme.hs` | layout styling and colours |
