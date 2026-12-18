# cadrlet — Pocket Console Lisp Cyberdeck

> Part of the **[LILAC](https://github.com/cl-LILAC)** (*Lisp-Integrated Linux Architecture & Core*) ecosystem alongside [generix](https://github.com/cl-LILAC/generix), [glish](https://github.com/cl-LILAC/glish), [lilac-init](https://github.com/cl-LILAC/lilac-init), and [lilac-os](https://github.com/cl-LILAC/lilac-os).

`cadrlet` is a console-only **Common Lisp computing environment** built on SBCL for turning low-RAM 32-bit netbooks (specifically the **Asus Eee PC 900A** — Atom N270, 1 GB RAM, 1024×600 8.9" matte LCD) into a fast, tactile, distraction-free cyberdeck and network cockpit for [`side2d`](https://github.com/cl-LILAC/side2d) agent fleets. It also runs natively in any 24-bit TrueColor terminal emulator on `x86_64` Linux.

A single persistent compressed SBCL image (`~12 MiB` on Alpine `x86`, with embedded [`glish`](https://github.com/cl-LILAC/glish)) paints a crisp **128×35** TrueColor character grid with sub-millisecond ANSI diffs and `2000 ms` idle deep sleep.

Build and test with a sibling `../cl-side2` checkout, or set `CL_SIDE2_DIR`
to its absolute path. Rebuild the Cadrlet image after updating the shared library.

## Highlights

- **Native `side2d` network cockpit** uses the shared `cl-side2` request and event code for `side2.v2` and `side2.phone.v1`. Cadrlet owns the native TCP dialer, polling and terminal UI. The shared Lisp transport handles WebSocket handshakes, queued writes, frame decoding and keepalives. Zero local VT100 emulation (`side2d` runs Ghostty VT on the host and streams styled `runs`), server-side Kitty keyboard encoding (`terminal.key`), primary-screen `terminal.scrollback` viewer (`PgUp`/`PgDn`, `Shift+Up/Down`, mouse wheel), wake-aware S3 auto-reconnect, and 4-level collapsible Fleet Tree (`Host → Space → Tab → Agent/Shell`) with `[f]` Recently Active filter, `λ UNREAD` sync, and Add (`n`) / Rename (`R`) / Delete (`d`) modals.
- **Embedded `F4 GLISH` + Live SBCL CLOS World:** Run POSIX pipelines (`ls | grep foo`), inline Lisp interpolation (`echo ,(+ 40 2)`), inspect/script live `*hosts*`/`*agents*`/`*inbox*`/`*current*` CLOS objects, or hit `Ctrl+O` to drop to a full-TTY interactive `glish -l` shell for `vim`/`htop`/`ssh`.
- **Direct Switchyard & Generix Integration:** `F10 YARD` fleet model board (hosts, CPU/RAM/GPU VRAM, workloads, SQLite device locks), `F5 NOTE` direct Switchyard `/api/notes` editor (SilverBullet-backed with CAS conflict protection + offline local fallback), Switchyard AI Quotas (`/api/ai-quota`) in `F6 HW` and Row 0, and restricted Lisp-to-Lisp bridge to remote Generix (`(gx-eval)`, `(gx-status)`, `(gx-windows)`, `(gx-notify)`).
- **Cyberdeck Juice & Zero-Waste Performance:**
  - **4 Themes (`F9` crossfade):** *Amber Phosphor* (`:amber`), *Phosphor Matrix* (`:matrix`), *Warm Paper* (`:paper`), and *Muted Slate* (`:slate`).
  - **Fullscreen Room Transitions (`t` in `F6 HW`):** key-abortable CRT scanline `:wipe` (default), Matrix `:decode` dissolve, `:curtain` iris, `:sweep` hairline, or `:off`.
  - **Matrix Digital Rain + Fleet Constellation Screensaver (`S` or idle):** press `m` to toggle Matrix Rain ↔ Starfield or `F9` to switch themes in-place.
  - **Double-Line Cyberdeck Modals (`╔═══╗` + drop shadow), Row-0 WS `▸◂` TX/RX Bus LED, and Bottom `λ>` Action Flash.**
  - **Zero-alloc hot paths:** `0.05–0.06 ms/frame` on `128×35` `F2 TERM` run-paint + ANSI diff, empty-diff `""` short-circuit (`0` terminal bytes emitted when idle), and adaptive `2000 ms` `poll(2)` deep sleep.
- **SGR-1006 Clickable & Scrollable UI + Live Touchpad Sensitivity:** Click room tabs, whisper pills, Desk tree rows/carets, question options, `F5` notes, `F6` hardware sliders/toggles, `F7` doc chapters, `F10` hosts/workloads, and `/` fuzzy matches — with scroll wheel everywhere and `Shift+drag` always preserving native `foot` copy/paste (plus `M` toggle). On the Eee PC, `libcadrlet_input.so` preloaded on `cage` provides live pointer sensitivity (`0.30×–8.00×`) and tap-to-click (`T`) without restarting the compositor.
- **Eee PC 900A Hardware & Boot Stack:** Minimal 32-bit Alpine Linux `x86` (`sys` install, `noatime`, `tmpfs` `/tmp` & `/var/log`, `zram` swap), PAM-backed `greetd` login (`cadrlet --greeter`) in `cage` (Pixman) + fullscreen `foot -F`, `CapsLock → Left Ctrl`, interactive power profiles (`1:COOL` 800 MHz + SHE `0x302` / `2:BAL` / `3:TURBO`), backlight udev permissions (`-`/`+`), and BusyBox `acpid` lid + power-button S3 sleep.

## Rooms (`F1`–`F7`, `F10` · or `Alt+1`..`7`, `Alt+0`)

| Key | Room | Purpose |
|---|---|---|
| `F1` | **Desk** | 4-level Fleet Tree (`Host→Space→Tab→Agent`), `[f]` Recently Active filter, `▲ ASK` question answering, `λ UNREAD`, `n`/`R`/`d` Add/Rename/Delete |
| `F2` | **Term** | Live attached `side2` terminal (`F8` flips `desktop-primary` ↔ `follow-active`), `PgUp`/`Shift+↑`/wheel `terminal.scrollback` & alt-screen scrolling |
| `F3` | **Log** | 128-column word-wrapped `transcript.tail` reader with collapsible tool calls and turn jumping (`n`/`p`) |
| `F4` | **Glish** | Embedded `glish` POSIX+Lisp shell & live SBCL CLOS object inspector (`Ctrl+O` full-TTY `glish -l`) |
| `F5` | **Note** | Direct Switchyard Notes (SilverBullet) + offline `~/notes/cadrlet.md` scratchpad |
| `F6` | **HW** | Wi-Fi (`w`), CPU temp/MHz, Power Profiles (`1`/`2`/`3`/`p`), BAT0 watts/sparkline, Backlight (`-`/`+`), Pointer Speed (`<`/`>` `0.30×–8.00×`) & Tap (`T`), Mouse UI (`M`), Room FX (`t`), Switchyard AI Quotas, & USB-Serial console |
| `F7` | **Docs** | Built-in interactive manual (press `?` anywhere for context-sensitive help) |
| `F10` | **Yard** | Switchyard Fleet Model Board (hosts, CPU/RAM/GPU VRAM, workloads, SQLite device locks) |

## Wi-Fi

After login, press `F6` then `w`, or click **[w] Wi-Fi**. The panel scans
in the background. Use `Tab` to switch adapters and `r` to scan again.
The active connection appears first, followed by saved networks (✓), then
other networks by signal strength. iwd reports personal security as PSK.
NetworkManager can also identify WPA2 and WPA3.

- Select a row with the arrows, `j`/`k`, the wheel or a click. Press `Enter`
  or click **Connect**. Saved and open networks connect directly.
- For a new personal network, type or paste the passphrase. `Ctrl+U` clears
  the field. `Enter` submits it and `Esc` cancels.
- `d` disconnects the current adapter. `x` or `Delete` forgets the selected
  profile after confirmation with `y`. `Esc` closes the panel. A submitted
  operation continues in the background.

Cadrlet uses `iwctl` with iwd first, then `nmcli` with NetworkManager.
The commands require `timeout` and the logged-in user's normal network
permissions. The PAM greeter shows link telemetry only. Enterprise networks
require a preconfigured profile.

Cadrlet masks input, clears its buffers, and sends passphrases over a pipe.
It keeps them out of command arguments, logs and files. **iwd can save a
passphrase on disk in its own profile** according to system policy. For a
new protected network on NetworkManager, Cadrlet uses a temporary profile
and requests the passphrase again on reconnect.

Use `cadrlet --demo` to try the Wi-Fi controls offline. The simulated Guest
network accepts `starlight`.

## Notes and reconnects

Reloading, opening another note, creating a note or exiting with unsaved
changes prompts for Save, Discard or Cancel. A failed save keeps the buffer.
When the main loop unwinds with edits, Cadrlet writes a private Markdown
draft under `$XDG_STATE_HOME/cadrlet/` (default `~/.local/state/cadrlet/`)
and prints its path. A forced kill or power loss cannot run this handler.
Cadrlet gives the entire endpoint list four seconds per connection attempt.
The UI remains interactive while resolving, dialing and waiting for the
upgrade. In Desk, `o` cancels a pending attempt and pauses automatic retries
until a manual reconnect. Letter keys stay with the editor and listener.
Retries use jittered exponential backoff capped at 30 seconds. One worker
owns setup. If the system resolver is still returning after cancellation,
a new dial waits for it without blocking the UI.

## Quick Build & Run

```sh
# Build C shims (libcadrlet_tty.so + libcadrlet_input.so) and run the Cadrlet tests
make shim && make test

# Test a private, authenticated daemon under the 128 MB heap limit
SIDE2D=../side2d/build/side2d python3 tests/side2-integration.py

# Build native x86_64 standalone SBCL executable (build/cadrlet)
make build-image

# Build 32-bit Alpine x86 binary + musl shims via podman (--arch 386)
make build-alpine-x86

# Run locally in any TrueColor terminal (demo mode or live side2ctl ws-serve)
./build/cadrlet --demo --theme matrix
./build/cadrlet --url wss://HOST:8782/v1 --token-file ~/.config/side2/phone_token
```

For v2 use `--url wss://HOST:8786/v2 --token-file ~/.config/cadrlet/token`.
Use a certificate name or IP from the server's subject alternative names. The client
verifies the server with OpenSSL before sending the Authorization header. Supply the
public trust bundle with `--tls-ca-file PATH`, `SIDE2_TLS_CA_FILE`, `:tls-ca-file` in
config.lisp or `tls_ca_file` in side2.conf. WSS defaults to the managed
`~/.config/side2/wss/ca.pem` when present, otherwise the system trust store.
Use WSS on every fallback route. Authenticated plaintext is limited to loopback.

## Documentation & Mockups

- **[`docs/DESIGN.md`](docs/DESIGN.md)** — Full hardware target, deployed Alpine `x86` + `greetd`/`cage`/`foot` stack, protocol & performance architecture, visual/juice system, mouse/input shim, and room specifications.
- **`F7 DOCS`** — Always-available built-in manual inside `cadrlet` itself.
- **`mockups/`** — Early interactive 1024×600 Eee PC 900A simulator (`mockups/cadrlet-simulator.html`) and terminal ANSI preview (`mockups/ansi-preview.py`).

### Terminal input

F11 passes the following key to the terminal, including a room shortcut.
Keyboard input can span reads. A standalone Escape waits up to 50 ms.
Bracketed paste sends one terminal paste request with no extra Return,
inserts text in the listener without running it, or inserts into the notebook
in insert mode as one undoable edit. Pastes larger than 256 KiB are discarded.

A full send queue pauses terminal input and holds the rejected key, burst
of up to 4,096 printable characters, or paste in memory. Use F12 then **r**
to retry on the same session and connection, or F12 then **d** to discard.
An uncertain write is never replayed automatically.

### Interactive work

Automatic Switchyard reads run in a worker. The UI discards replies for
views it has left. A remote note save keeps any edits made while it was
pending, and the next save uses the acknowledged revision. Note writes
are serialized and never retried automatically.

An ordinary F4 shell command can run while you navigate or type the next
one. Press Enter after the first command finishes to submit the next
line. Commands that evaluate live Lisp, including Glish interpolation,
still run on the UI thread because they can mutate the running application.
Ctrl+O hands the terminal to the interactive shell until it exits.
