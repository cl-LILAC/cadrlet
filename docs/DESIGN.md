# cadrlet — Architecture & Design Document

> Status: **Phase 0 (Design & Interactive Mockups)** — 2026-12-14

## 1. Vision

`cadrlet` explores a focused design challenge: **what does a genuinely comfortable, joyful, console-only Lisp computing environment feel like on a 2008 8.9" netbook?**

Rather than forcing a modern graphical desktop onto a 32-bit Intel Atom with Intel GMA 950 graphics, `cadrlet` embraces the constraints of a crisp **128×37** text-mode canvas and turns the **Asus Eee PC 900A** into a dedicated, instant-wake personal cockpit:

1. **Primary role:** Supervising, answering, and steering remote coding agents (`claude`, `codex`, `agy`) across a home fleet via **`side2d`** (`side2.phone.v1`).
2. **Secondary role:** A cozy, zero-distraction Lisp desk — live REPL/`glish` listener, offline Markdown notebook, hardware control, and a USB-serial field console for retro/embedded bring-up.

---

## 2. Target Hardware & OS Substrate

### 2.1 Reference Hardware: Asus Eee PC 900A
- **CPU:** Intel Atom N270 (32-bit `i686`, 1.6 GHz, 1 core / 2 threads, SSE2/SSSE3)
- **RAM:** 1 GB DDR2 (design ceiling; 2 GB upgrade is optional bonus headroom)
- **Display:** 8.9" matte TN LCD, **1024×600** native resolution
  - At `8×16` cell metrics: **128 columns × 37 rows** (4 px top/bottom margin)
  - At `9×16` cell metrics: **113 columns × 37 rows**
  - At `7×14` cell metrics: **146 columns × 42 rows** (dense mode)
- **Storage:** Working internal flash SSD (low write endurance, modest IOPS)
- **Power:** Working battery + lid suspend/resume
- **Network:** Atheros AR5007EG (`ath5k` mainline driver, firmware-free)
- **Keyboard:** Compact 8.9" layout (small right-Shift and arrow cluster — punishes heavy multi-modifier chords)

### 2.2 OS Base: Minimal Alpine Linux 32-bit (`x86`)
`cadrlet` intentionally uses **Alpine Linux `x86` + OpenRC** as its boring, battle-tested appliance substrate so 32-bit musl/BIOS quirks never leak into the main `x86_64`/`aarch64` [LILAC](https://github.com/cl-LILAC/lilac-os) OS track.

- **Install mode:** Standard **`sys` install** to internal storage (NOT `diskless` all-in-RAM mode, which would burn 150–250 MiB of the 1 GB RAM holding static binaries).
- **Flash protection & RAM hygiene:**
  - Mount root with `noatime,commit=60`
  - Small `tmpfs` mounts for `/tmp` and `/var/log`
  - **256–512 MiB `zram` swap** as a graceful safety net
- **System services:** `openrc`, `iwd` (Wi-Fi), `chrony` (NTP), `openssh` (SSH tunnels/access), optional `tailscaled` with `GOMEMLIMIT=64MiB` (or kernel WireGuard / plain `ssh -L` on home LAN for near-zero RAM overhead).
- **Console display layer:**
  - Preferred: **`kmscon`** (DRM/KMS userspace console with FreeType/HarfBuzz/UTF-8, truecolor + 256-color, rendering **`Generix CADR Mono`** directly with zero X11/Wayland overhead).
  - Fallback: **`fbterm`** (256 colors + FreeType).
  - Raw Linux `fbcon` is avoided for normal use because its 16-color palette and 256/512-glyph PSF cap mangle `side2` `#rrggbb` runs and modern agent glyphs (`●`, `✗`, `❯`, spinners, box-drawing).
- **Boot target:** Autologin / minimal lock on `tty1` launching the persistent `cadrlet` SBCL image directly; `tty2` reserved for an emergency Alpine shell.

### 2.3 Memory Budget (1 GB Target)
| Component | Estimated RSS |
|---|---|
| Linux kernel + OpenRC + `iwd` + `chrony` | ~45–60 MiB |
| `kmscon` + FreeType font atlas (`Generix CADR Mono`) | ~20–30 MiB |
| Single persistent `cadrlet` SBCL core (`--dynamic-space-size 96`, `:compression t`) | ~40–85 MiB |
| Transport (`ssh -L` ~5 MiB, or `tailscaled` capped with `GOMEMLIMIT=64MiB`) | ~5–65 MiB |
| **Total active footprint** | **~110–240 MiB** (750+ MiB free) |

### 2.4 Build & Packaging Strategy
- **Never compile ASDF systems on the Atom N270.**
- Alpine `community` already packages **`sbcl`** for `x86` (`libzstd` compressed cores, ~32 MiB installed).
- Build and dump the standalone compressed `cadrlet` SBCL executable inside a 32-bit Alpine container (`podman --arch 386`) on a fast host, then deploy the single binary/core over SSH to the Eee PC.

---

## 3. Runtime & Protocol Architecture

### 3.1 Single Persistent SBCL World
Instead of spawning separate SBCL processes per pane or shell (slow cold-start and duplicate heaps on 1 GB RAM), `cadrlet` runs as **one long-lived SBCL process**:
- Instant room switching, shared CLOS object graph, live self-inspection and hot redefinition from the Listener (`F4`).
- Single `poll(2)`-driven event loop multiplexing:
  1. Local TTY stdin (raw `termios`, reusing the tiny C11 shim approach from `glish`)
  2. One or more `side2` WebSocket FDs (fleet aggregator or direct per-host `ws-serve` connections)
  3. Optional local PTY / USB-serial FD (`F6`)
  4. Timer ticks (clock, battery/Wi-Fi poll, WebSocket heartbeat/reconnect backoff, coalesced redraw)

### 3.2 Native `side2.phone.v1` Wire Client (Pure Common Lisp)
`cadrlet` talks exclusively to **`side2ctl ws-serve`** (documented in `side2/docs/PHONE_PROTOCOL.md`) over Tailscale WireGuard or an `ssh -L` port forward (`ws://`):

- **Pure-CL RFC 6455 WebSocket client:** ~150 lines over `sb-bsd-sockets` + pure-CL SHA-1/Base64 + `Authorization: Bearer <token>` header.
- **Pure-CL JSON:** Reuses the zero-dependency RFC 8259 JSON parser/serializer from `glish/lisp/data.lisp`.
- **Zero CFFI/TLS fragility on 32-bit musl:** Encryption and host authentication are handled by Tailscale or OpenSSH.
- **Zero local VT100 emulator:**
  - `side2d` runs Ghostty VT on the remote host and pushes coalesced `terminal.snapshot` / `terminal.diff` frames containing pre-parsed `lines` and styled `runs` (`t`, `fg`, `bg`, `a`, `u`).
  - `cadrlet` paints those `runs` straight into its virtual cell grid.
  - Local keystrokes are mapped cleanly to `terminal.key` (`{"key": ..., "mods": ...}`), letting Ghostty on `side2d` emit accurate cursor-key and Kitty Keyboard Protocol sequences for `claude`, `codex`, and `agy`.
- **Supported protocol flows:**
  - `welcome`, `inbox.list`, `workspace.get` — fleet spaces, tabs, terminals, pending questions
  - `terminal.summary` — live status (`working`, `blocked`, `idle`, `exited`, `attention`, `unread`)
  - `question.answer` — atomic, stale-safe answering of `side2_ask_user` prompts (with `prompt_epoch` & `request_id`)
  - `space.create`, `tab.create` — launch `shell`, `claude`, `codex`, or `agy` on any connected host
  - `terminal.attach` (`desktop-primary` or `follow-active`), `terminal.detach`, `terminal.resize`, `terminal.input`, `terminal.paste`, `terminal.key`
  - `transcript.find`, `transcript.tail` — offset-based UTF-8-safe JSONL transcript streaming

### 3.3 Clean Virtual Cell-Grid Seam
All rooms render into an internal 2D cell grid (`cols × rows` of grapheme, fg, bg, attrs, underline, presentation-tag):
- A minimal diff emitter writes only changed spans to stdout ANSI escapes (`CSI` cursor moves + SGR deltas), keeping redraws flicker-free and low-CPU on the Atom N270.
- Because the entire UI speaks standard ANSI through this cell grid, `cadrlet` can be developed, tested, and daily-driven inside a 128×37 terminal window on any Linux workstation before ever touching the Eee PC.
- A future direct `/dev/fb0` or DRM dumb-buffer backend (for 1px hairlines or pixel glyphs) only needs to swap the ~150-line emitter beneath the cell grid.

---

## 4. Visual & Aesthetic System

### 4.1 Calm Craft Over "Hacker Clutter"
- **Typography:** `Generix CADR Mono` (clean geometric monospace with `::`, `=>`, `λ=>` ligatures and crisp status glyphs `●`, `◆`, `▲`, `✗`, `❯`).
- **Borderless / hairline zones:** No double-line ASCII box spam. Separate zones with subtle background luminance shifts, 1-row reverse-video / muted section headers, and thin `│` / `─` dividers only where they earn their column/row.
- **Signal-only color semantics:** Calm monochrome/warm base; color means *state*, never decoration:
  - **Amber:** `blocked` / needs attention / pending `side2_ask_user`
  - **Green:** `working` / active / connected
  - **Red:** fault / disconnected / error exit
  - **Cyan / Blue:** active focus / selection / `follow-active` authority
  - **Muted:** `idle`, metadata, timestamps, dim chrome
- **Built-in Day & Night Themes** (1-key toggle, `F9` or `(set-theme ...)`):
  1. **Amber Phosphor** *(Night default)* — warm charcoal `#12100d`, parchment-amber ink `#e8c588`, burnt-amber accents. Easy on eyes in a dark room.
  2. **Warm Paper** *(Daylight)* — matte cream `#f3efe6`, deep charcoal ink `#1f1d1a`, terracotta/forest/slate signals. Crisp and legible on the 900A's matte TN panel in bright rooms.
  3. **Muted Slate** *(Neutral)* — cool deep slate `#13171d`, soft off-white `#d7dde6`, Generix-inspired cool cyan & amber signals.

### 4.2 Spatial Discipline (Max 2 Panes on 8.9")
Arbitrary 4-way splits feel claustrophobic on 128×37. Every screen uses one of three deliberate layouts:
1. **The Desk (Home / Overview):** 1-row top status bar + scannable fleet/agent list + right-hand (or lower) preview of the selected agent's pending question or recent transcript turns + 1-row bottom Interactor/keybar.
2. **Full-Bleed Focus:** 100% of the screen minus a single **1-row Whisper Bar** (for an attached `side2` terminal, reflowed transcript, notebook writing, or Listener).
3. **Master–Detail (2-pane max):** Compact Inbox (~38 cols) beside Transcript/Terminal (~90 cols), or a 10-row Listener docked beneath an inspected object/buffer.

---

## 5. Interaction Model: Lisp-Native Console UX

### 5.1 Text-Mode Presentations & Jump Labels
Every rendered region can tag cells with a live CLOS object (`side2-agent`, `side2-question`, `side2-space`, `transcript-turn`, `note-buffer`, `hw-sensor`):
- Press **`g`** (outside raw terminal passthrough) to illuminate dim 1–2 letter jump labels (`a`, `s`, `d`, `f`...) inline beside every visible object and action.
- Tap the label to select, act on, or inspect that object — zero trackpad required, zero 14-arrow-key crawls.

### 5.2 Always-Ready Bottom Interactor (`glish` / Lisp)
- Press **`:`** (or `Alt+X` / click the bottom bar) to focus the 1-row Interactor.
- Accepts both terse human commands (`attach claude-1`, `theme paper`, `new claude steam-machine`, `brightness 60`) and live Common Lisp / `glish` forms (`(blocked-agents)`, `(answer *q* 0)`, `(inspect *selected*)`).
- Context-aware tab completion and type hints (`Attach [agent]:`, `Answer [question]:`).
- TUI actions optionally echo their equivalent Lisp form in the status whisper, teaching the scripting vocabulary naturally.

### 5.3 Inline Condition & Restart Strip
Network drops, expired tokens, or stale `question.answer` epochs never crash or throw ugly stack dumps. Following `glish/lisp/restarts.lisp`, recoverable conditions render a clean 1-row bottom restart picker:
```text
! side2@steam-machine disconnected (EHOSTUNREACH)  [r] Retry now  [b] Backoff  [o] Work offline  [i] Inspect
```

### 5.4 Interrupt-and-Return Bounce-Back
While full-screen in the Notebook (`F5`), Transcript (`F3`), or Listener (`F4`), the 1-row Whisper Bar softly surfaces urgent attention:
```text
F5 NOTEBOOK  field-notes.md                        ▲ 1 BLOCKED: claude@steam-machine [Alt+A]   BAT 78%  21:42
```
- Press **`Alt+A`** (or `a` in navigation mode) → jumps straight to the blocked prompt.
- Tap **`1`–`9`** to answer the `side2_ask_user` question (or enter custom reply).
- Press **`Backspace` / `Alt+;`** → bounces right back to the exact room and cursor position you left.

### 5.5 Keyboard Ergonomics for the 900A
One clean rule prevents both chord fatigue and getting trapped inside a remote agent TUI:
- **Navigation / Cockpit mode (`F1`, `F3`, `F5`, `F6`, overlays):** Single-key ergonomics — `j`/`k` or arrows, `Enter`, `g` jump labels, `:` Interactor, `a` next attention, `t` toggle view (`desktop-primary`/`follow-active` or split), `?` quick help strip.
- **Attached Terminal Passthrough (`F2`):** Every normal key (including `Ctrl+C`, `Ctrl+O`, `Esc`, `Tab`, arrows) passes straight to `side2d` via `terminal.key` / `terminal.input`. **Only** clean hardware keys remote agents don't use are intercepted locally:
  - `F1`–`F6`: switch rooms immediately
  - `F8`: toggle `desktop-primary` (viewport pan) vs `follow-active` (resize remote PTY)
  - `F9`: cycle theme (Amber / Paper / Slate)
  - `F12` (or `Alt+Space`): open cockpit command/escape bar without sending anything to the agent

---

## 6. The Six Rooms (`F1`–`F6`)

| Room | Key | What lives here |
|---|---|---|
| **Desk** | `F1` | Model-board view of all connected `side2d` hosts, spaces, agents, and pending `side2_ask_user` cards. Right pane shows live preview of the selected question (with 1-key answer options) or latest agent output. `n` creates a new space/tab (`claude`/`codex`/`agy`/`shell`). |
| **Terminal** | `F2` | Full-bleed live view of the attached `side2` session painted directly from `terminal.snapshot`/`terminal.diff` `runs`. In `desktop-primary` mode, shows a subtle viewport indicator (`VIEW 128×35 of 160×48 · auto-follow`) with `Shift+Arrows` / `Alt+HJKL` panning so your desktop layout is untouched. `F8` flips to `follow-active` to resize the remote PTY to fit the 900A cleanly. |
| **Transcript** | `F3` | Native 128-column word-wrapped reader over `transcript.find` + `transcript.tail`. Collapsible tool calls, crisp role headers (`USER`, `ASSISTANT`, `TOOL`), incremental tailing, and jump-to-terminal (`Enter`). Ideal for reading long responses comfortably on 8.9". |
| **Listener** | `F4` | Live SBCL + `glish` REPL where every connected host, space, agent, question, buffer, and hardware sensor is a live CLOS object (`*hosts*`, `*agents*`, `*inbox*`, `*current*`). Includes compact object inspector and tabular `format-table` output. |
| **Notebook** | `F5` | Calm, distraction-free offline-first Markdown scratchpad & daily field journal (`~/notes/`). Syncs to SilverBullet/git when online; supports optional inline Lisp evaluation blocks. |
| **Field** | `F6` | Local machine & hardware room: battery charge/wattage/runtime, screen backlight control, Wi-Fi (`iwd`) status & network switcher, Tailscale/SSH tunnel health, clean suspend, plus a lightweight USB-serial console buffer (for Sun Ultra 25 OpenBoot, MNT Reform, or embedded hardware). |

---

## 7. Phased Roadmap

- **Phase 0 — Design & Mockups (Current):**
  - Lock down visual hierarchy, 128×37 layout proportions, themes, jump labels, and room transitions via an interactive 1024×600 HTML simulator and terminal ANSI preview.
  - Validate Alpine `x86` package picture (`sbcl`, `kmscon`, `fbterm`, `iwd`, `tailscale`) in a 32-bit Alpine container (`podman --arch 386`) and confirm SBCL thread/socket/core-dump behavior under `--dynamic-space-size 96`.
- **Phase 1 — Core Engine & `side2` Wire Slice (Desktop-First):**
  - Virtual 2D cell-grid + ANSI diff emitter + raw TTY input loop.
  - Pure-CL RFC 6455 WebSocket client + `side2.phone.v1` protocol layer (`welcome`, `inbox.list`, `question.answer`, `terminal.attach`/`diff`/`key`, `transcript.tail`).
  - Dogfood live against `side2ctl ws-serve` in a 128×37 terminal on `steam-machine`.
- **Phase 2 — Full Lisp Cockpit:**
  - Presentations & jump labels (`g`), bottom `glish`/Lisp interactor (`:`), inline Condition/Restart strip, `F1`–`F6` rooms, Day/Night themes, interrupt-and-return bounce-back, offline Notebook.
- **Phase 3 — Eee PC 900A Alpine Bring-Up:**
  - Automated Alpine `x86` build/deploy scripts, `kmscon` + `Generix CADR Mono` font configuration, `iwd`/Tailscale/SSH tunnel setup, lid suspend/resume reconnect hook, hardware room (`F6`) sysfs bindings.
