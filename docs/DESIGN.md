# cadrlet — Architecture & Design Document

> Status: **Live & Deployed on Asus Eee PC 900A** (Alpine Linux 3.25 `x86`, 256/256 tests passing) — updated 2026-12-15

## 1. Vision

`cadrlet` explores a focused design challenge: **what does a genuinely comfortable, joyful, console-only Lisp computing environment feel like on a 2008 8.9" netbook?**

Rather than forcing a heavy graphical desktop onto a 32-bit Intel Atom with Intel 945GSE graphics, `cadrlet` embraces a crisp **128×35** TrueColor text-mode canvas and turns the **Asus Eee PC 900A** into a dedicated, instant-wake personal cyberdeck:

1. **Primary role:** Supervising, answering, and steering remote coding agents (`claude`, `codex`, `agy`, and shells) across a home fleet via **`side2d`** (`side2.phone.v1`).
2. **Secondary role:** A cozy, zero-distraction Lisp desk — embedded `glish` + SBCL REPL, Switchyard fleet board & AI quotas, SilverBullet-backed Markdown notes, remote Generix Lisp-to-Lisp bridge, local hardware control, and a USB-serial field console for retro/embedded bring-up.

---

## 2. Target Hardware & Deployed OS Substrate

### 2.1 Reference Hardware: Asus Eee PC 900A
- **CPU:** Intel Atom N270 (32-bit `i686`, 800 MHz–1.6 GHz, 1 core / 2 threads, SSE2/SSSE3) with ASUS Super Hybrid Engine (`cpufv`)
- **RAM:** 1 GB DDR2 (`~384 MiB` zram swap safety net)
- **Display:** 8.9" matte TN LCD, **1024×600** native resolution (`i915` DRM/KMS)
  - Fullscreen `foot -F` with `[csd] size=0` and `8×17` cell metrics: **128 columns × 35 rows** (`595 / 600 px` vertical utilization, zero bezel waste)
- **Storage:** Internal flash SSD mounted `noatime`, with `tmpfs` on `/tmp` and `/var/log`
- **Power & Thermals:**
  - Healthy `BAT0` + BusyBox `acpid` handling lid close (`/etc/acpi/LID/00000080`) and power button (`/etc/acpi/PWRF/00000080`) via `/usr/local/sbin/cadrlet-suspend` (`echo mem > /sys/power/state`, 6 s wake bounce guard, Wi-Fi reassociation).
  - `/usr/local/sbin/cadrlet-power-tune {cool|balanced|turbo}` (persisted in `/var/lib/cadrlet/power-profile`, least-privilege passwordless `doas` via `/etc/doas.d/z-cadrlet-power.conf`): `cool` locks Atom N270 to `800 MHz` (`powersave`) + SHE `cpufv=2` (`0x302`) + HDA/PCI runtime PM, dropping draw from `11.4 W → 10.1 W` and `coretemp` from `43°C → 38°C`.
  - `/etc/udev/rules.d/90-backlight.rules` grants `video` group `g+w` on `/sys/class/backlight/*/brightness` for live `-`/`+` dimming in `F6 HW`.
- **Input:** Compact 8.9" keyboard (`XKB_DEFAULT_OPTIONS=ctrl:nocaps` maps `CapsLock → Left Ctrl`) + **ETPS/2 Elantech Touchpad** (`serio1`) with live sensitivity (`0.30×–8.00×`) & tap-to-click via `libcadrlet_input.so`.
- **Network:** Atheros AR5007EG (`ath5k`, firmware-free) + `tailscaled` (`GOMEMLIMIT=64MiB`) + OpenSSH.

### 2.2 OS Base & PAM Boot Flow (Alpine Linux 3.25 `x86`)
`cadrlet` runs on a minimal **Alpine Linux `x86` + OpenRC** standard `sys` install:

- **Display & Compositor Stack:** Instead of legacy `kmscon`/`fbterm`, the deployed stack uses **`greetd`** on `tty1` (`tty2`–`tty6` remain emergency `getty`s) launching **`cage` 0.3.1** (`WLR_RENDERER=pixman`, single-app Wayland kiosk compositor) running fullscreen **`foot -F`** (`/etc/cadrlet/foot.ini`, TrueColor, HarfBuzz/UTF-8, SGR-1006 mouse, local `scrollback-*` bindings disabled so `Shift+PgUp/Dn` reach `cadrlet`).
- **PAM Greeter (`cadrlet --greeter`):** `greetd` starts `/usr/local/bin/cadrlet-greeter-launch` as unprivileged user `greetd` (`video`, `input`, `seat`), presenting `cadrlet`'s own double-line phosphor login screen speaking the native `greetd` `AF_UNIX` IPC protocol (`$GREETD_SOCK`). After real PAM authentication, `greetd` hands off to `/usr/local/bin/cadrlet-session` → `/usr/local/bin/cadrlet-shell` (`cadrlet --no-intro`, dropping to `glish -l` on `q`, returning to PAM login on `exit`).
- **Live Touchpad / Mouse Shim (`c/cadrlet_input.c` → `/usr/local/lib/libcadrlet_input.so`):** Preloaded via `LD_PRELOAD` on `cage` only (`env -u LD_PRELOAD` keeps `foot`/`cadrlet`/`glish` clean). Wraps `libinput_get_event` and `libinput_event_pointer_get_{dx,dy}[_unaccelerated]`, checking `~/.config/cadrlet/pointer.conf` (`speed=`, `tap=`) mtime at most every 250 ms for instant, restart-free sensitivity (`0.30×–8.00×`) and tap-to-click control from `F6 HW`.

### 2.3 Off-Device Build & Packaging
- **Never compile ASDF systems on the Atom N270.**
- `make build-alpine-x86` compiles `libcadrlet_tty.so`, `libcadrlet_input.so`, `libglish_spawn.so`, and dumps the standalone compressed `cadrlet` SBCL executable (`~12.0 MiB`, `--dynamic-space-size 128`, `:compression t`, with `glish` compiled in) inside an Alpine 3.25 `i386` container (`podman --arch 386`), deployed over SSH to `/usr/local/bin/cadrlet`.

---

## 3. Runtime, Performance & Protocol Architecture

### 3.1 Single Persistent SBCL World & Performance Model
`cadrlet` runs as **one long-lived SBCL process** (`lisp/ui.lisp`) multiplexing via `poll(2)` (`c/cadrlet_tty.c`):
1. Local TTY stdin (raw `termios`, CSI/CSI-u/SS3/UTF-8 + SGR-1006 mouse decoder in `lisp/grid.lisp`)
2. Signal pipe (`SIGWINCH`, `SIGTERM`, `SIGINT`)
3. `side2` WebSocket FD (non-blocking RFC 6455 client in `lisp/ws.lisp`)
4. Optional USB-serial FD (`F6 HW`)

**Atom N270 Performance Optimizations:**
- **Zero-alloc `F2 TERM` run painting (`paint-terminal-runs`):** Writes whole Ghostty runs directly into the cell grid (eliminating ~4,480 per-frame `(string ch)` allocations) and skips color parsing for off-screen runs.
- **Typed `(speed 3)` cell-grid + empty-diff short-circuit (`lisp/grid.lisp`):** Fast zero-alloc decimal SGR writer (`write-uint-fast`), typed simple-array loops, and `grid-diff-ansi` returns `""` (0 bytes) whenever no cell or cursor changed — keeping `foot` and `cage` Pixman completely asleep on no-op refreshes.
- **Measured:** 100× full `128×35` `F2 TERM` run-paint + ANSI diff frames complete in **5–6 ms (`0.05–0.06 ms/frame`)**.
- **Adaptive `poll(2)` deep sleep (`compute-poll-timeout-ms`):** Sleeps **2000 ms** when idle (waking instantaneously on stdin or WS packets), dropping to **220 ms** only when visibly animating (screensaver active, blocked whisper pulse, working spinner on `F1 DESK`, active reconnect, or brief TX/RX/action LED flash). Idle sessions emit **0 bytes** and ~**1 voluntary context switch / 3.2 s**.
- **S3 Wake Detection (`detect-wake-and-schedule-reconnect`):** Compares `get-universal-time` wall-clock deltas against `CLOCK_MONOTONIC` (which pauses during S3) to detect resume immediately, close stale TCP sockets, reconnect, and reattach `F2 TERM`.

### 3.2 Native `side2.phone.v1` Wire Client (`lisp/side2.lisp`)
Pure Common Lisp WebSocket + JSON client talking to `side2ctl ws-serve` over Tailscale (`wss://side2.example.org:8782/v1`):
- **State & Fleet Management:** `welcome`, `inbox.list`, `workspace.get`, `terminal.summary`, `space.create`, `tab.create`, `terminal.close`, `tab.close`, `space.delete`, `terminal.rename`, `tab.rename`, `space.rename`, `terminal.clear_flags` (synced read/unread state).
- **Prompts & TUI-Blocked Cards:** `prompt.answer` on v2 and `question.answer` on v1 (atomic with `prompt_epoch` & `request_id`), plus `WAITING ON TERMINAL QUESTION / APPROVAL` card when an agent is `blocked` in-terminal without a `side2_ask_user` prompt.
- **Live Terminal & Scrollback:** `terminal.attach` (`desktop-primary` / `follow-active`), `terminal.detach`, `terminal.resize`, `terminal.input`, `terminal.key` (server-side Ghostty Kitty key encoding), `terminal.scrollback` (chunked primary-screen history for `agy`/`claude`/`codex`/`bash`), plus SGR-1006 wheel synthesis (`ESC[<64` / `ESC[<65`) for alternate-screen TUIs (`active_screen=1`).
- **Transcripts:** `transcript.find`, `transcript.tail` (offset-based UTF-8-safe JSONL streaming).

### 3.3 Fleet Bridges (`lisp/switchyard.lisp`, `lisp/generix.lisp`, `lisp/glish-bridge.lisp`)
- **Switchyard Direct HTTPS (`lisp/switchyard.lisp`):** CA-pinned TLS client via `curl` for `GET /api/snapshot` (`F10 YARD` hosts/workloads/locks), `GET /api/ai-quota` (`F6 HW` + Row-0 `Q:%` pill), and direct `/api/notes` CRUD (`F5 NOTE` backed by SilverBullet with revision CAS).
- **Generix Lisp-to-Lisp Bridge (`lisp/generix.lisp`):** Talks to `generix-mcp` (local or via restricted Ed25519 SSH command) for `(gx-status)`, `(gx-windows)`, `(gx-bus)`, `(gx-merge)`, `(gx-notify)`, and live `(gx-eval '(...))` inside Generix's SBCL image.
- **Embedded `glish` (`lisp/glish-bridge.lisp`):** Compiles `glish` directly into `cadrlet`'s image for `F4 GLISH` (smartly routing pure Lisp forms to SBCL in package `:cadrlet` and shell pipelines / `,expr` interpolations to `glish`), with `Ctrl+O` suspending the alt-screen cleanly into full-TTY `glish -l`.

---

## 4. Visual System & Cyberdeck Juice (`lisp/grid.lisp`, `lisp/juice.lisp`)

### 4.1 Four Themes (`F9` 3-frame RGB Crossfade)
1. **Amber Phosphor (`:amber`)** *(Default)* — warm charcoal `#12100d`, parchment-amber `#e8c588`, burnt-amber accents.
2. **Phosphor Matrix (`:matrix`)** — deep CRT black-green `#050c07`, luminous emerald `#49ff8a`, mint-cyan highlights.
3. **Warm Paper (`:paper`)** *(Daylight)* — matte cream `#f3efe6`, deep charcoal ink `#1f1d1a`, legible in bright light.
4. **Muted Slate (`:slate`)** — cool deep slate `#13171d`, off-white `#d7dde6`, Generix-inspired cyan & amber signals.

### 4.2 Tactile Cyberdeck Effects (Zero Idle Overhead)
- **CRT Phosphor Boot Intro (`play-crt-boot-intro`):** ~420 ms horizontal beam → vertical iris → POST checks (skip on any key; `--no-intro` disables).
- **Fullscreen Room Transitions (`play-fullscreen-transition`, `[t]` in `F6 HW`):** Key-abortable 4-frame (~80–110 ms) transitions between rooms:
  - `:wipe` *(default)* — bright CRT scanline beam sweeps top-to-bottom revealing the new room row-by-row.
  - `:decode` — Matrix hex/katakana glyph dissolve resolving into the target room.
  - `:curtain` — horizontal CRT iris expanding outward from center.
  - `:sweep` — rows 1–2 phosphor hex-decode hairline.
  - `:off` — instant zero-frame switch.
- **Matrix Digital Rain + Fleet Constellation Screensaver (`S` or idle):** Sparse katakana/hex/lambda digital rain drifting behind a floating double-line HUD clock, date/battery/quota line, and live agent constellation. Press `m` to toggle Matrix Rain ↔ Starfield or `F9` to switch themes without waking.
- **Double-Line Cyberdeck Modals (`grid-draw-box`):** `╔═══╗` frames + drop shadow on `/` Fuzzy Picker, `n`/`d`/`R` Add/Delete/Rename dialogs, screensaver HUD, and PAM greeter card.
- **Telemetry Signals:** Row-0 live WS `▸◂` TX/RX bus LED, bottom `λ>` bright green `◈` action flash on saves/renames/creates/profile changes, 24-sample Unicode sparklines in `F6 HW` & `F10 YARD`, and optional `\a` alert bell (`b` in `F6`).

---

## 5. Interaction Model: Keyboard + SGR-1006 Mouse

### 5.1 Keyboard Ergonomics
- **Global keys (work everywhere, even in `F2 TERM`):** `F1`–`F7` / `F10` (and `Alt+1`..`7` / `Alt+0`), `F8` sizing toggle, `F9` theme crossfade, `F12` escape/interactor, `Alt+A` next blocked, `Alt+U` next unread, `Alt+;` interrupt-and-return, `Alt+P` fuzzy picker.
- **Navigation rooms (`F1`, `F3`, `F6`, `F7`, `F10`):** Single-key ergonomics (`j`/`k`, `PgUp`/`PgDn`, `/` fuzzy, `g` jump labels, `:` interactor, `?` context docs, `S` screensaver, `q` quit).
- **Live input rooms (`F2`, `F4`, `F5`):** Normal keys go directly to the remote agent, `glish`/Lisp prompt, or Markdown editor. In `F2 TERM`, `Shift+Left/Right` pass straight through to remote TUIs (e.g. Codex), while `PgUp`/`PgDn` and `Shift+Up/Down` scroll `terminal.scrollback` or synthesize alt-screen wheel events.
- **Inline Lisp Restart Strip:** Network drops render a recoverable bottom bar (`[r] Retry  [o] Work offline  [i] Inspect`) instead of crashing.

### 5.2 SGR-1006 Clickable & Scrollable UI (`ESC[?1000h` + `ESC[?1006h`)
- **Clicks + scroll wheel only** (no motion tracking → 0 wakeups on cursor movement), backed by a per-frame hitbox registry (`add-hitbox!`).
- **Clickable elements:** Row-0 room tabs & whisper pill; `F1 DESK` tree rows (click select, click caret/double-click fold, double-click agent → `F2 TERM`) & `[1-9]` question options; `F5 NOTE` sidebar; `F6 HW` power profiles, backlight `[-]`/`[+]`/bar, pointer `[<]`/`[>]`/bar/`Tap[T]`, `Mouse[M]`, `FX[t]`, `Bell[b]`, `AI QUOTAS [r]`; `F7 DOCS` chapters; `F10 YARD` hosts/workloads; `/` fuzzy matches.
- **Scroll wheel:** Scrolls `F2 TERM` scrollback/alt-screen (right-click or row-1 click snaps to live), `F1` tree, `F3` log, `F4` glish history, `F5` notes, `F6` serial, `F7` docs, `F10` yard, and `/` fuzzy list.
- **Native copy/paste preserved:** Hold **`Shift` + drag** in `foot` anytime to select/copy natively, or press **`M`** in `F6 HW` (or `:mouse`) to toggle app mouse capture off/on cleanly.

---

## 6. The Eight Rooms

| Room | Key | What lives here |
|---|---|---|
| **Desk** | `F1` | 4-level collapsible Fleet Tree (`Host → Space → Tab → Agent/Shell`) or Flat Urgency List (`Tab`), `[f]` Recently Active filter (<20 m or urgent/working/unread), `[e]` show/hide exited, `λ UNREAD` group, `1..9` question answering, TUI-blocked card, Add (`n`), Rename (`R` for Shell/Tab/Space), Delete (`d`), and Bell clear (`x`). |
| **Term** | `F2` | Full-bleed live view of the attached `side2` session painted directly from `terminal.snapshot`/`terminal.diff` runs, with `F8` toggling `desktop-primary` ↔ `follow-active` and native `terminal.scrollback` viewing (`PgUp`/`PgDn`/`Shift+↑↓`/wheel, `Home`/`End`/`Esc`). |
| **Log** | `F3` | 128-column word-wrapped reader over `transcript.find` + `transcript.tail`, pinned to latest reply (`FOLLOW`), with `n`/`p` turn jump and `Space` collapsible `TOOL` turns. |
| **Glish** | `F4` | Embedded `glish` POSIX+Lisp shell & live SBCL REPL over CLOS objects (`*app*`, `*hosts*`, `*agents*`, `*inbox*`, `*current*`, `*sy*`, `*gx*`), side-by-side Object Inspector (`Tab`), `Up`/`Down` history, and `Ctrl+O` full-TTY `glish -l` escape. |
| **Note** | `F5` | Direct Switchyard `/api/notes` (SilverBullet) browser & Markdown editor with CAS revision safety plus offline `~/notes/cadrlet.md` fallback. |
| **HW** | `F6` | Live CPU load/temp/MHz/SHE mode, interactive Power Profiles (`1:COOL`/`2:BAL`/`3:TURBO`/`p`), BAT0 & wattage sparkline, Backlight (`-`/`+`), Pointer Speed (`<`/`>` `0.30×–8.00×`) & Tap (`T`), Mouse UI (`M`), Room FX (`t`), RAM/zram/SBCL heap, Wi-Fi RSSI sparkline, Switchyard AI Quotas (`r`), and USB-serial console (`/dev/ttyUSB0 @ 115200 8N1`). |
| **Docs** | `F7` | Built-in 7-chapter interactive manual (press `?` in any room for context-sensitive jump + `Alt+;` bounce-back). |
| **Yard** | `F10` | Switchyard Fleet Model Board: live hosts (CPU/RAM/GPU VRAM + CPU sparkline), workloads (`f` running/all, `h` host filter), and SQLite device lock ledger. |
