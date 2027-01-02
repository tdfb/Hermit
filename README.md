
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

- By itself Hermit talks only to `127.0.0.1`: to your model server and, if you
  set one up, your [search program](#web-search). Nothing goes to the internet
  until you say yes.
- The model can ask to read a web page or to search. You see the full address or
  the words first. The default answer is **No**, and each one needs its own
  yes. No setting or "allow" button changes that.
- A page is fetched with a plain GET with no cookies. Redirects are not
  followed: the model has to ask again for the new address.
- When you start typing a chat's first message, Hermit already sends your model
  server what goes before your words: its instructions, yours, the attached
  folders' paths and the tool descriptions. A server like llama-server keeps what
  it has read, so the reply starts sooner. What you are typing is not sent until
  you send it.
- Proxy environment variables are ignored.
- Links in replies are shown as text and are not clickable. Images are never
  loaded. Nothing in a reply can make a request by itself.
- Commands have no network unless you approve that one command with
  [internet access](#commands).
- Hermit's own network code is in [`src/Net.hs`](src/Net.hs).

**Read the address before allowing it.** A web page or a file can try to talk a
model into putting parts of your chat into the next address it asks for.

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
make dev        # quick unoptimised build for working on the code: build/dev/hermit
make appimage   # creates dist/Hermit-x86_64.AppImage
make test       # checks folder and sandbox limits, theme files, model names, web pages and speech text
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

The folder button under the message box attaches a folder to **one chat**. Attach
as many as you like. Each starts **Read-only**; click that word to change it to
**Read and write**. The model looks only when it needs to, and each look and
change is noted in the chat.

- It can list, read, search and find files by name, and see uncommitted git
  changes (Linux).
- In a **Read and write** folder it can also create files and change them. You
  see the change first, and nothing is written until you say yes.
- These file tools skip hidden files and folders, don't follow links, and reach
  nothing outside the folder. [Commands](#commands) do see hidden files.
- Your whole home folder, a drive, a network share and system folders such as
  `/tmp` and `/run` can't be attached. A hidden folder, or one inside a hidden
  folder, can only be read-only.
- **Remove** a folder with the × beside it. What the model got from folders and
  commands is no longer sent to it; replies that quoted it stay in the chat.
- **Deleting the chat** deletes the folder's path and everything read, with the
  chat. Your files are not touched.
- What is read counts toward the model's context: up to 40 KB per read and
  200 KB per message, and less per read when the [context is
  small](#a-full-context).
- It needs a model that supports tool calling.

**Read a change before allowing it.** Anything you later run or build, such as a
script or a Makefile, can do whatever you can.

### A full context

When the server says how long the model's context is, Hermit keeps to it:

- One read, command or page brings in at most a quarter of it, less as it
  fills. A long file is read in several pieces.
- At about three quarters full, Hermit asks what to do:
  - **Drop old reads:** what earlier tool calls brought back is replaced by a
    note, and the model can call them again.
  - **Summarize:** the model writes a summary and carries on from it. Details can
    be lost or wrong. It is asked with thinking off, so that the room goes to the
    summary. Hermit adds its own list of the files and lines already read, and
    asks the model not to go through them again.
  - **Answer now:** it stops reading and replies with what it has. Closing the
    box does the same.
- It asks the same if the server refuses a request as too long.
- Tick **Do this for the rest of this chat** and it does that by itself, up to
  10 times in one reply. It asks again if it can't: nothing left to drop, or a
  summary that failed or freed too little. The tick is forgotten when Hermit
  closes. A reply still ends after 25 rounds of tool calls or 200 KB read.
- If a reply runs out of room, in the context or at the server's limit on reply
  length, Hermit says so under it. A tool call cut off part way isn't run. If it
  all went on thinking, with no answer, the same step is tried again with
  thinking off, which then stays off for the rest of that reply.
- Without the tick you're asked up to twice in a reply. Past either number the
  model is told to answer.

Your chat on screen stays complete; only what the model is sent changes. After
either of the first two the server reads the shortened chat again, so expect a
pause. Detaching a folder also removes a summary that may repeat its files.

## Commands

Linux only. The model can run commands such as your tests or a build, **if you
switch it on** for a chat with the terminal button under the message box. It is
off in every new chat.

You see each command in full and answer **No** (the default), **Yes**, or
**Allow for the rest of this chat**. Allowing lasts until you close Hermit or
change that chat's folders or settings.

Each command runs in a [bubblewrap](https://github.com/containers/bubblewrap)
sandbox:

| It sees | It doesn't see or do |
| --- | --- |
| system programs and `/etc`, read-only | the rest of your home folder: SSH keys, browser data, your chats and their key |
| the chat's folders, including hidden files such as `.env` | the network, including programs on this computer |
| an empty home and `/tmp` of its own, thrown away afterwards | `sudo`, your running programs, your environment variables |

- A command is stopped after two minutes, with everything it started. Long
  output is cut to its start and end.
- A command can't change what git would run later, outside the sandbox: the
  `config` and `hooks` of the repository at the top of a folder, or where git
  looks for them. Where a folder has no repository yet, a command can't make
  one there, so run `git init` yourself.
- This doesn't cover everything. It doesn't reach submodules, hooks kept among
  your files (as husky does), or a repository a command lays out somewhere
  else: in a subfolder, or as loose files in a folder that has none. Editors run
  git by themselves, so look over what a command created.
  `git config --global safe.bareRepository explicit` stops the loose-files kind.
- A command isn't run if a link has taken the place of an attached folder or of
  something in its `.git`.
- The model can ask for **internet access** for one command. That is always
  asked, even after "Allow". Such a command can also reach programs listening on
  this computer, and could send anything in the folders elsewhere.
- `git push` won't work, since your keys aren't there. Programs you installed
  in your home folder (with pip, nvm, cargo, ghcup) aren't there either.

The limits of this: a sandbox is not a virtual machine, and a fault in the
kernel could let a program out. There is no limit on memory or on how many
processes a command starts. A command can talk to a program that listens on a
socket file inside an attached folder. And as with changes, what it writes in
your folders may run later with your full rights.

`make deps` installs bubblewrap. Without a working one the terminal button is
greyed out, and hovering over it says why.

### Ubuntu 24.04

Ubuntu stops programs from creating user namespaces, which bubblewrap needs, and
24.04 has no rule that lets it (`bwrap: loopback: Failed RTM_NEWADDR`). Ubuntu
provides one to switch on:

```sh
sudo apt install apparmor-profiles
sudo install -m 0644 /usr/share/apparmor/extra-profiles/bwrap-userns-restrict /etc/apparmor.d/
sudo apparmor_parser -r /etc/apparmor.d/bwrap-userns-restrict
```

Know what this opens: any program that runs `bwrap` may then create user
namespaces, which make kernel bugs easier to exploit. The rule keeps what runs
inside from getting extra privileges. To undo it:

```sh
sudo apparmor_parser -R /etc/apparmor.d/bwrap-userns-restrict
sudo rm /etc/apparmor.d/bwrap-userns-restrict
```

## Web search

The model can search the web through [SearXNG](https://github.com/searxng/searxng),
a search program that runs on your computer and passes the words to public
search engines. It is optional.

```sh
sudo apt install python3-venv git
sh packaging/searxng.sh          # install and start, on 127.0.0.1:8888
sh packaging/searxng.sh remove   # take it out again
```

Hermit offers the search whenever it finds the program running, and asks you
before every search. The engines see your words and your IP address. For a
SearXNG of your own on another port, put the number in
`~/.config/hermit/searchport`; it needs the `json` format switched on.

## Tools and skills

**Tools…** in the sidebar sets each tool to **Automatic** (goes ahead), **Ask
First** or **Excluded** (the model isn't offered it). Looking at files is
Automatic to begin with, everything else asks, and the two web tools can't be
made Automatic.

| Tool | Does |
| --- | --- |
| `ls`, `read_file`, `file_glob_search`, `grep_search` | list, read, find and search files |
| `view_diff` | uncommitted git changes (Linux) |
| `create_new_file`, `single_find_and_replace`, `edit_existing_file` | change files |
| `run_terminal_command` | commands (Linux) |
| `fetch_url_content`, `search_web` | the web |
| `read_skill` | your skills |

A **skill** is a note of yours about how to do a particular job, which the model
reads when it needs it. Put `name.md`, or `name/SKILL.md`, in
`~/.config/hermit/skills` (`%APPDATA%\hermit\skills` on Windows). A
`description:` line, or else the first line, tells the model what it is for.

## Windows

Windows support is new. It is built and given a short automatic test on a
Windows server, and has not been tried on a desktop PC.

It is not built on every change, so it can be older than the Linux version.

**Get it:** open the repository's Actions tab, choose the latest successful
"Windows" run and download `Hermit-windows-x86_64` (you need to be signed in to
GitHub). To build a new one there, choose "Windows", then "Run workflow". Unzip it anywhere and run `hermit.exe`. The program is not signed, so
Windows may warn you the first time.

**Under Wine**, Hermit switches to the fontconfig text renderer by itself,
because text comes out garbled otherwise. Set `PANGOCAIRO_BACKEND` to choose
the renderer yourself.

What differs from Linux:

- The chat key is kept in Windows Credential Manager, as
  `io.github.tdfb.Hermit/chat-key`.
- Chats and preferences are in `%APPDATA%\hermit`. Standing instructions go in
  `%APPDATA%\hermit\instructions.txt`; Notepad is fine for writing it.
- There is no speech yet, and no commands or git changes. Files work the same.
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
- While a reply is coming, Enter holds your message above the box, and it is
  sent when the reply is done. **Send now** doesn't wait: if a command or other
  tool is running, the message joins the chat when it finishes; otherwise the
  reply stops, what was written is kept, and your message goes. The pencil puts
  it back in the box and the cross drops it. Stopping the reply (Esc) sends
  nothing.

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
- Tools need a model that supports tool calling. Others still chat.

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
| `src/Agent.hs` | the tool loop and permission checks |
| `src/Tools.hs` | the tools and their settings |
| `src/Sandbox.hs` | where commands run |
| `src/Diff.hs` | the change shown to you |
| `src/Skills.hs` | your skill files |
| `src/Store.hs` | saved chats |
| `src/Attach.hs` | dropped files and chat titles |
| `src/Folder.hs` | the folders attached to a chat, and the file tools |
| `src/Context.hs` | how much context a chat takes |
| `src/Room.hs` | what gets cut when the context fills up |
| `src/Gauge.hs` | the ring that shows it |
| `src/Export.hs` | Markdown export |
| `src/Vault.hs` | encryption |
| `src/Keyring.hs`, `src/keyring.c` | the login keyring |
| `src/keyring_win.c` | the same for Windows |
| `src/Markdown.hs` | formatting replies |
| `src/Main.hs` | starting up |
| `src/Window/State.hs` | what the window knows |
| `src/Window/Build.hs` | its layout, buttons and keys |
| `src/Window/Conversation.hs` | showing a chat and sending |
| `src/Window/Reply.hs` | a reply as it streams in |
| `src/Window/Composer.hs` | the message box and editing |
| `src/Window/Sidebar.hs` | the list of chats |
| `src/Window/Models.hs` | finding and choosing a model |
| `src/Window/Access.hs` | folders, commands and tool settings |
| `src/Window/Voice.hs` | the speech buttons |
| `src/Window/Usage.hs` | filling the context ring |
| `src/Window/Themes.hs` | the theme list |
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
