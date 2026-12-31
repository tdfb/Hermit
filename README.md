
# Hermit

Warning: vibecoded.

A small GTK chat window for models running on your own computer, written in
Haskell. It works with anything that offers an OpenAI-compatible API on
`127.0.0.1`, such as Ollama or LM Studio.

The layout follows Open WebUI: saved chats in a collapsible sidebar (grouped by
date, searchable, rename and delete), a model picker at the top left, and a
rounded message box. Replies are formatted from Markdown, with code blocks you
can copy. It deliberately leaves out workspaces, notes, channels, folders and
image attachments.

## Network behaviour

- Hermit talks to the model server on `127.0.0.1` and nothing else, until you
  click **Allow once**.
- The model can ask to read a web page. You see the full address first. The
  default answer is **Deny**, and each request needs its own yes.
- A request is a plain GET with no cookies. Redirects are not followed: the
  model has to ask again for the new address.
- Proxy environment variables are ignored.
- Links in replies are shown as text and are not clickable. Images are never
  loaded. Nothing in a reply can make a request by itself.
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
make test       # checks folder limits, theme files, model names and speech text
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

## Speech (optional)

Speak your messages and have replies read to you, in English or Brazilian
Portuguese. [Whisper](https://github.com/ggml-org/whisper.cpp) and
[Piper](https://github.com/OHF-Voice/piper1-gpl) do it on your computer; nothing
is sent anywhere, and each runs only while you use it. Linux only for now.

```sh
sudo apt install python3-venv curl alsa-utils
packaging/speech.sh          # a small speech model, 190 MB
packaging/speech.sh large    # or a larger one, 575 MB: more accurate, slower
```

This installs into `~/.local/share/local-speech`, shared with
[Lantern](https://github.com/tdfb/Lantern), and downloads about 600 MB (1 GB
with `large`). The speech model and voices are checked against checksums in the
script. Piper itself and the Python packages it needs come from PyPI at a pinned
Piper version, without checksums. Start Hermit again afterwards; to remove
speech, delete that folder.

- **The microphone button** starts listening, and the square ends it. The words
  go into the message box for you to check and send. Esc cancels. A recording
  stops by itself after two minutes.
- **The speaker under a reply** reads it aloud, without code or web addresses.
  Tick **Read replies aloud** in the sidebar to hear each new reply.
- Naming your language in the sidebar makes writing down about twice as fast as
  **any language**.
- The recording is kept in a file only you can read while it is written down,
  then deleted. It is never saved with the chat.

The buttons only appear when the engines are installed.

## Folders

The folder button under the message box gives **one chat** a folder to read.
The model lists and opens files only when it needs them, and each look is noted
in the chat.

- **Read-only.** Nothing is written. Hidden files and folders are skipped, links
  are not followed, and nothing outside the folder can be reached.
- Your whole home folder, a drive or a network share can't be attached.
- **Remove** it with the × above the message box. What the model read from it is
  no longer sent to the model; replies that quoted it stay in the chat.
- **Deleting the chat** deletes the folder's path and everything read, with the
  chat. Your files are not touched.
- What is read counts toward the model's context: up to 40 KB per read and
  100 KB per message.
- It needs a model that supports tool calling.
- Web requests still ask every time. Look at the address: a file could talk the
  model into putting its contents there.

## Windows

Windows support is new. It is built and given a short automatic test on a
Windows server, and has not been tried on a desktop PC.

**Get it:** open the repository's Actions tab, choose the latest successful
"Windows" run and download `Hermit-windows-x86_64` (you need to be signed in to
GitHub). Unzip it anywhere and run `hermit.exe`. The program is not signed, so
Windows may warn you the first time.

**Under Wine**, Hermit switches to the fontconfig text renderer by itself,
because text comes out garbled otherwise. Set `PANGOCAIRO_BACKEND` to choose
the renderer yourself.

What differs from Linux:

- The chat key is kept in Windows Credential Manager, as
  `io.github.tdfb.Hermit/chat-key`.
- Chats and preferences are in `%APPDATA%\hermit`. Standing instructions go in
  `%APPDATA%\hermit\instructions.txt`; Notepad is fine for writing it.
- There is no speech yet.
- The System theme is light, even if Windows is in dark mode. Pick Dracula or
  Julia for dark.

The build is defined in [`.github/workflows/windows.yml`](.github/workflows/windows.yml).

## Use

```sh
hermit          # looks for Ollama (11434), LM Studio (1234) and llama-server (8080)
hermit 9000     # or only at the port you name, for a server elsewhere
```

For LM Studio, start its local server first. If no server is running yet,
Hermit keeps checking and connects when one appears. It remembers the model you
used last.

A model that `llama-server` names by its file is shown by family, version, size
and variant: `/path/to/Qwen4-35B-A3B-Q4_K_M-00001-of-00003.gguf` is listed as
`Qwen4 35B`. Abliterated and uncensored models are marked as such, going by
their names. The quantisation shows when it is all that tells two apart, and
hovering shows the full name.

For a model with reasoning levels, such as Qwen4 (`xhigh`, `high`, `low`,
`off`), a second list beside the model's name picks how long it thinks.

- Enter sends, Shift+Enter starts a new line.

| Key | Does |
| --- | --- |
| Ctrl+N | new chat |
| Ctrl+Shift+N | temporary chat: never saved, gone once you leave it |
| Ctrl+K | search chats |
| Ctrl+B | show or hide the sidebar |
| Ctrl and + or − | larger or smaller text (Ctrl+0 for normal) |
| Esc | stop a reply, a recording or reading aloud, or cancel an edit |

- To answer one part of a reply, select it and click **Reply** (also in the
  right-click menu). It goes into the message box as a quotation, and you can add
  more than one. A selection stays within one paragraph, list item, table cell or
  code block.
- Beside the model's name is the folder it is stored in, when the server says
  (Ollama and llama-server do; LM Studio doesn't). Hermit doesn't search your
  files for it.
- Text between ``` lines in your own messages, such as a dropped file, is shown
  as a code block with a copy button. The rest stays exactly as you typed it.
- The pencil under your last message lets you change it and send it again. The
  arrow beside Copy asks for a new reply. **Both replace the old reply**, so
  copy it first if you want to keep it.
- Drop a text file on the chat area to put its contents in your message, where
  you can see and trim what will be sent. Up to 20 files at a time and 120 KB
  in one message. A full 120 KB needs about 40k tokens of context
  (`OLLAMA_CONTEXT_LENGTH=40960` for Ollama), and earlier messages in the chat
  use the same space.
- A reasoning model's thinking is folded under **Thought**.
- The small ring beside the send button fills as the chat fills the model's
  context. Click it for the figure. It turns a warning colour at 80% and
  another when the chat no longer fits. It works once the model has answered at
  least once since Hermit started, and needs a server that reports its context
  length (Ollama, LM Studio or llama-server). The count is an estimate.
- For **standing instructions** sent with every chat, put them in a plain text
  file, up to 8000 characters. It isn't encrypted.

  ```sh
  mkdir -p ~/.config/hermit
  echo "Answer in Portuguese." > ~/.config/hermit/instructions.txt
  ```
- **Export…** in a chat's menu saves it as a Markdown file. **That file is not
  encrypted**, though only your account can read it. A message holding images or
  HTML is written as a code block, so opening the file loads nothing from the
  internet.
- A reply is shown as typed while it arrives, and formatted when it finishes.
- A reply you stop stays on screen but is not remembered by the model.
- A fetched page is cut to 8000 characters. If a model seems to lose track
  after reading one, raise its context length (`OLLAMA_CONTEXT_LENGTH` for
  Ollama).
- Web access needs a model that supports tool calling. Others still chat.

## Your data

Saved chats are **encrypted** with a random key that Hermit keeps in your
Ubuntu login keyring. There is nothing to type: the keyring unlocks when you log
in. **If the keyring is lost or reset, your chats can't be recovered.** To start
over, delete `~/.local/share/hermit`.

- One file per chat in `~/.local/share/hermit/chats`, holding the title,
  messages, any files you dropped in, the model's thinking and any pages it
  fetched. Deleting a chat deletes its file.
- Files are sealed with ChaCha20-Poly1305. The key is named "Hermit chat
  encryption key" in the Passwords and Keys app.
- Chats from the build that used a passphrase are moved over the first time you
  open this one.
- Plain-text chats from an earlier build are encrypted the first time you open
  Hermit. Their old contents may still be recoverable from the disk.
- Preferences in `~/.config/hermit` (themes, last model, text and window size)
  are not encrypted.

This keeps your chats from other user accounts and from someone who copies the
files or removes the disk. It does **not** protect them from anyone using your
logged-in session, from other programs running as you, from an administrator who
installs spying software, or from whatever your model server logs. Lock your
screen when you step away. With automatic login, check that your keyring still
has a password.

## Themes

System (follows your desktop), Dracula, and Julia (Monokai colours, from VS
Code's theme file). Pick one at the bottom of the sidebar.

**Add custom…** in the same list takes a JSON file. It can name its own colours:

```json
{
  "name": "Paper",
  "colors": { "bg": "#f6f1e4", "fg": "#2d2a24", "accent": "#8a5a2b" }
}
```

The colours are `bg` (main area), `fg` (text), `side` (sidebar), `raised`
(boxes), `muted` (dim text), `border`, `accent`, `model` (the model's name) and
`notes`. Only `bg` and `fg` are required; the rest are worked out from them. To
change a few colours of a built-in theme instead, add `"base": "Dracula"` or
`"base": "Julia"` and name only those.

A VS Code colour theme file works too. Hermit takes the closest colours it has,
so it won't look exactly as in VS Code. A file that only includes another theme
file isn't enough; use the one that holds the colours.

Added themes are copied to `~/.config/hermit/themes`
(`%APPDATA%\hermit\themes` on Windows). Adding one with the same name replaces
it; delete its file there to remove it.

## Code

| File | Contents |
| --- | --- |
| `src/Net.hs` | every network connection |
| `src/Agent.hs` | the tool loop and permission check |
| `src/Store.hs` | saved chats |
| `src/Attach.hs` | dropped files and chat titles |
| `src/Folder.hs` | the folder attached to a chat |
| `src/Context.hs` | how much context a chat takes |
| `src/Gauge.hs` | the ring that shows it |
| `src/Export.hs` | Markdown export |
| `src/Vault.hs` | encryption |
| `src/Keyring.hs`, `src/keyring.c` | the login keyring |
| `src/keyring_win.c` | the same for Windows |
| `src/Markdown.hs` | formatting replies |
| `src/Main.hs` | the window |
| `src/Transcript.hs` | message widgets |
| `src/Think.hs` | `<think>` tags |
| `src/Widgets.hs` | dialogs and GTK helpers |
| `src/Theme.hs` | layout styling and colours |
| `src/Palette.hs` | reading theme files |
| `src/Speech.hs` | microphone, Whisper and Piper |
| `src/Speakable.hs` | a reply as it is read aloud |
| `src/Settings.hs` | small preferences such as the theme and last model |
| `src/Sizing.hs` | text size and window size |

## License

GPL-3.0-only. See [LICENSE](LICENSE).
