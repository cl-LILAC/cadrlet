# cadrlet — Pocket Console Lisp Cyberdeck

> Part of the **[LILAC](https://github.com/cl-LILAC)** (*Lisp-Integrated Linux Architecture & Core*) ecosystem alongside [generix](https://github.com/cl-LILAC/generix), [glish](https://github.com/cl-LILAC/glish), [lilac-init](https://github.com/cl-LILAC/lilac-init), and [lilac-os](https://github.com/cl-LILAC/lilac-os).

`cadrlet` is a console-only **Common Lisp computing environment** built on SBCL for reviving low-RAM 32-bit netbooks (specifically the **Asus Eee PC 900A**) as a calm, tactile, distraction-free cyberdeck and network cockpit for [`side2d`](https://github.com/esko997/side2) agent fleets.

No X11, no Wayland, no browser, no Electron — just a single persistent SBCL image painting a crisp **128×37** character grid on a minimal 32-bit Alpine Linux console.

## Design Pillars

- **100% Native `side2d` Network Cockpit:** Speaks `side2.phone.v1` (UTF-8 JSON over RFC 6455 WebSocket via `side2ctl ws-serve` over Tailscale or SSH tunnel). Zero local VT100 emulation (`side2d` runs Ghostty VT on the host and streams styled `runs` diffs), zero Kitty keyboard friction (`terminal.key` is encoded server-side), and zero heavy CFFI/TLS dependencies.
- **Text-Mode Presentations & Live Objects:** Every visible agent, space, `side2_ask_user` prompt, transcript turn, note, and hardware sensor is a live CLOS object in one inspectable SBCL world — addressable by 1–2 letter Vimium-style jump labels or from the always-ready bottom `glish`/Lisp interactor.
- **Visual Calm on 8.9" (1024×600):** Borderless/hairline zones, signal-only color semantics, max 2 panes at once, `Generix CADR Mono` typography via `kmscon`, and instant switching between Daylight (Warm Paper) and Night (Amber Phosphor / Muted Slate) themes.
- **Interrupt-and-Return Ergonomics:** A 1-line whisper bar surfaces blocked agents while you read or write; one keypress answers a `side2_ask_user` prompt and bounces you straight back to your exact cursor position.
- **Built for the 900A's Keyboard & 1 GB RAM:** Single-key navigation everywhere outside raw terminal passthrough, full key passthrough inside attached terminals (only `F1`–`F6` / `F12` intercepted), and a single pre-dumped compressed SBCL core (`--dynamic-space-size 96`) on Alpine `x86`.

## Documentation & Mockups

- **[`docs/DESIGN.md`](docs/DESIGN.md)** — Full hardware target, OS substrate, protocol architecture, visual system, room specifications, keyboard model, and phased roadmap.
- **`mockups/`** — Interactive 1024×600 Eee PC 900A console simulator (`mockups/cadrlet-simulator.html`) and terminal-runnable 128×37 ANSI preview script (`mockups/ansi-preview.py`).

## Rooms (`F1`–`F6`)

| Key | Room | Purpose |
|---|---|---|
| `F1` | **Desk** | Fleet & Attention Inbox (`side2` spaces/agents, pending `side2_ask_user` prompts, live preview) |
| `F2` | **Terminal** | Attached live `side2` terminal (`desktop-primary` auto-panning or `follow-active` resize) |
| `F3` | **Transcript** | Clean 128-column reflowed `transcript.tail` reader for long agent output |
| `F4` | **Listener** | Live SBCL / `glish` REPL & CLOS object inspector over connected hosts and local state |
| `F5` | **Notebook** | Distraction-free offline-first Markdown scratchpad (syncs to SilverBullet/git when online) |
| `F6` | **Field** | Hardware status (battery, backlight, Wi-Fi, Tailscale, suspend) & USB-serial console |
