# cadrlet — Pocket Console Lisp Cyberdeck

> Part of the **[LILAC](https://github.com/cl-LILAC)** (*Lisp-Integrated Linux Architecture & Core*) ecosystem alongside [side2d](https://github.com/cl-LILAC/side2d), [cl-side2](https://github.com/cl-LILAC/cl-side2), [generix](https://github.com/cl-LILAC/generix), [glish](https://github.com/cl-LILAC/glish), [lilac-init](https://github.com/cl-LILAC/lilac-init), and [lilac-os](https://github.com/cl-LILAC/lilac-os).

`cadrlet` is a console-only **Common Lisp computing environment** built on SBCL for turning low-RAM 32-bit netbooks (specifically the **Asus Eee PC 900A** — Atom N270, 1 GB RAM, 1024×600 8.9" matte LCD) into a fast, tactile, distraction-free cyberdeck and network cockpit for [`side2d`](https://github.com/cl-LILAC/side2d) agent fleets. It also runs natively in any 24-bit TrueColor terminal emulator on `x86_64` and `arm64` Linux.

A single persistent compressed SBCL image (`~12 MiB` on Alpine `x86`, with embedded [`glish`](https://github.com/cl-LILAC/glish)) paints a crisp **128×35** TrueColor character grid with sub-millisecond ANSI diffs and `2000 ms` idle deep sleep.

![cadrlet F1 Desk room in Amber Phosphor theme showing fleet attention list, pending prompt, and recent transcript](docs/screenshots/cadrlet-desk-amber.png)

![cadrlet F4 Listener room in Slate theme showing live SBCL + glish REPL and CLOS object inspector](docs/screenshots/cadrlet-listener-slate.png)

## Highlights

- **Native `side2d` network cockpit:** Uses shared [`cl-side2`](https://github.com/cl-LILAC/cl-side2) request, reducer, and WebSocket framing logic for `side2.v2` and `side2.phone.v1`, paired with Cadrlet's native TCP dialer and terminal UI. Zero local VT100 emulation (`side2d` runs `libghostty-vt` on the host and streams styled frames), server-side Kitty keyboard encoding (`terminal.key`), primary-screen `terminal.scrollback` viewer (`PgUp`/`PgDn`, `Shift+Up/Down`, mouse wheel), wake-aware S3 auto-reconnect, and a 4-level collapsible Fleet Tree (`Host → Space → Tab → Agent/Shell`) with `[f]` Recently Active filter, `λ UNREAD` sync, and Add (`n`) / Rename (`R`) / Delete (`d`) modals.
- **Embedded `F4 GLISH` + live SBCL CLOS world:** Run POSIX pipelines (`ls | grep foo`), inline Lisp interpolation (`echo ,(+ 40 2)`), inspect and script live `*hosts*`/`*agents*`/`*inbox*`/`*current*` CLOS objects, or press `Ctrl+O` to drop into a full-TTY interactive `glish -l` shell for `vim`/`htop`/`ssh`.
- **Direct Switchyard & Generix integration:** `F10 YARD` fleet board (hosts, CPU/RAM/GPU VRAM, workloads, SQLite device locks), `F5 NOTE` Switchyard `/api/notes` editor (SilverBullet-backed with CAS conflict protection + offline local fallback), AI quota telemetry in `F6 HW` and Row 0, and a restricted Lisp-to-Lisp bridge to remote Generix (`(gx-eval)`, `(gx-status)`, `(gx-windows)`, `(gx-notify)`).
- **Cyberdeck polish & zero-waste performance:**
  - **4 themes (`F9` crossfade):** *Amber Phosphor* (`:amber`), *Phosphor Matrix* (`:matrix`), *Warm Paper* (`:paper`), and *Muted Slate* (`:slate`).
  - **Fullscreen room transitions (`t` in `F6 HW`):** key-abortable CRT scanline `:wipe` (default), Matrix `:decode` dissolve, `:curtain` iris, `:sweep` hairline, or `:off`.
  - **Screensaver (`S` or idle):** Matrix Digital Rain and Fleet Constellation starfield (`m` toggles mode; `F9` switches themes in place).
  - **Zero-alloc hot paths:** `0.05–0.06 ms/frame` on `128×35` `F2 TERM` paint + ANSI diff, empty-diff short-circuit (`0` terminal bytes emitted when idle), and adaptive `2000 ms` `poll(2)` deep sleep.
- **SGR-1006 clickable & scrollable UI + touchpad tuning:** Click room tabs, whisper pills, Desk tree rows/carets, question options, notes, hardware sliders/toggles, doc chapters, fleet workloads, and `/` fuzzy matches, with scroll wheel support and `Shift+drag` preserving native `foot` copy/paste (plus `M` toggle). On the Eee PC, `libcadrlet_input.so` preloaded on `cage` adjusts pointer sensitivity (`0.30×–8.00×`) and tap-to-click (`T`) live without restarting the compositor.
- **Eee PC 900A hardware & boot stack:** Minimal 32-bit Alpine Linux `x86` (`noatime`, `tmpfs` `/tmp` & `/var/log`, `zram` swap), PAM-backed `greetd` login (`cadrlet --greeter`) in `cage` (Pixman) + fullscreen `foot -F`, `CapsLock → Left Ctrl`, interactive power profiles (`1:COOL` 800 MHz + SHE `0x302` / `2:BAL` / `3:TURBO`), backlight udev control (`-`/`+`), and BusyBox `acpid` lid + power-button S3 sleep.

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

## Quick Build & Run

Build and test with a sibling `../cl-side2` checkout (or set `CL_SIDE2_DIR` to its absolute path). Rebuild the Cadrlet image after updating `cl-side2`.

```sh
# Build C shims (libcadrlet_tty.so + libcadrlet_input.so) and run the test suite
make shim && make test

# Test against a private, authenticated side2d under the 128 MB heap limit
SIDE2D=../side2d/build/side2d python3 tests/side2-integration.py

# Build native x86_64 standalone SBCL executable (build/cadrlet)
make build-image

# Build 32-bit Alpine x86 binary + musl shims via podman (--arch 386)
make build-alpine-x86

# Build Debian ARM64 binary + shims via podman (--arch arm64)
make build-debian-arm64

# Run locally in any TrueColor terminal (offline demo or live side2.v2 WSS)
./build/cadrlet --demo --theme matrix
./build/cadrlet --url wss://HOST:8786/v2 --token-file ~/.config/cadrlet/token
```

For legacy `side2.phone.v1` endpoints use `--url wss://HOST:8782/v1 --token-file ~/.config/side2/phone_token`. Use a DNS name or IP present in the server certificate's Subject Alternative Names: Cadrlet verifies the server via OpenSSL before sending the `Authorization` header. Supply a public trust bundle with `--tls-ca-file PATH`, `SIDE2_TLS_CA_FILE`, `:tls-ca-file` in `config.lisp`, or `tls_ca_file` in `side2.conf` (defaulting to `~/.config/side2/wss/ca.pem` when present, otherwise the system trust store). Use WSS on every fallback route; authenticated cleartext is limited to loopback.

## Wi-Fi

Press `F6` then `w` (or click **[w] Wi-Fi**) to scan, connect, disconnect, or forget networks in the background via `iwd` (`iwctl`) or NetworkManager (`nmcli`). Passphrases are masked and piped directly to the backend rather than passed in argv or logs; try it offline in `cadrlet --demo` (the simulated Guest network accepts `starlight`). See [docs/operations.md#wi-fi](docs/operations.md#wi-fi) for full keybindings and credential-storage notes.

## Documentation & Mockups

- **[docs/DESIGN.md](docs/DESIGN.md)** — Hardware target, deployed Alpine `x86` + `greetd`/`cage`/`foot` stack, protocol & performance architecture, visual/juice system, mouse/input shim, and room specifications.
- **[docs/operations.md](docs/operations.md)** — Operational details for Wi-Fi controls, unsaved note recovery, reconnect backoff, `F11`/`F12` terminal input & backpressure, and background workers.
- **`F7 DOCS`** — Built-in interactive manual available inside `cadrlet`.
- **[mockups/simulator.html](mockups/simulator.html)** & **[mockups/ansi-preview.py](mockups/ansi-preview.py)** — Interactive 1024×600 Eee PC 900A browser simulator and terminal ANSI room previewer.
