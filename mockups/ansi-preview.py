#!/usr/bin/env python3
"""Render 128x37 truecolor ANSI previews of cadrlet rooms directly in your terminal.

Usage:
  python3 mockups/ansi-preview.py [--theme amber|paper|slate] [--room desk|terminal|transcript|listener|notebook|field|all]
"""

import argparse
import sys

COLS = 128
ROWS = 37

THEMES = {
    "amber": {
        "bg": (18, 16, 13),
        "bg2": (27, 23, 18),
        "bg_sel": (48, 39, 26),
        "bar_bg": (34, 28, 20),
        "fg": (232, 197, 136),
        "dim": (136, 114, 82),
        "rule": (68, 56, 40),
        "amber": (255, 184, 77),
        "green": (146, 204, 126),
        "red": (235, 111, 92),
        "cyan": (132, 198, 209),
        "tag_bg": (232, 174, 78),
        "tag_fg": (18, 16, 13),
    },
    "paper": {
        "bg": (243, 239, 230),
        "bg2": (233, 227, 214),
        "bg_sel": (218, 209, 192),
        "bar_bg": (224, 217, 203),
        "fg": (31, 29, 26),
        "dim": (118, 110, 98),
        "rule": (196, 188, 174),
        "amber": (184, 98, 18),
        "green": (43, 122, 68),
        "red": (181, 52, 42),
        "cyan": (26, 102, 132),
        "tag_bg": (31, 29, 26),
        "tag_fg": (243, 239, 230),
    },
    "slate": {
        "bg": (19, 23, 29),
        "bg2": (26, 32, 41),
        "bg_sel": (38, 49, 64),
        "bar_bg": (29, 36, 47),
        "fg": (215, 221, 230),
        "dim": (119, 132, 150),
        "rule": (52, 63, 79),
        "amber": (242, 184, 92),
        "green": (118, 209, 148),
        "red": (235, 111, 119),
        "cyan": (116, 199, 236),
        "tag_bg": (116, 199, 236),
        "tag_fg": (19, 23, 29),
    },
}


def fg(rgb):
    return f"\x1b[38;2;{rgb[0]};{rgb[1]};{rgb[2]}m"


def bg(rgb):
    return f"\x1b[48;2;{rgb[0]};{rgb[1]};{rgb[2]}m"


RESET = "\x1b[0m"
BOLD = "\x1b[1m"


class Canvas:
    def __init__(self, theme):
        self.t = THEMES[theme]
        self.rows = [
            [( " ", self.t["fg"], self.t["bg"], False) for _ in range(COLS)]
            for _ in range(ROWS)
        ]

    def fill(self, y, x, w, color_bg):
        if 0 <= y < ROWS:
            for i in range(max(0, x), min(COLS, x + w)):
                ch, f, _, b = self.rows[y][i]
                self.rows[y][i] = (ch, f, color_bg, b)

    def put(self, y, x, text, color_fg=None, color_bg=None, bold=False):
        if not (0 <= y < ROWS):
            return
        cf = color_fg or self.t["fg"]
        for i, ch in enumerate(text):
            cx = x + i
            if 0 <= cx < COLS:
                _, _, cur_bg, _ = self.rows[y][cx]
                self.rows[y][cx] = (ch, cf, color_bg if color_bg is not None else cur_bg, bold)

    def hline(self, y, x=0, w=COLS):
        self.put(y, x, "─" * w, self.t["rule"])

    def vline(self, x, y0, y1):
        for y in range(y0, y1):
            self.put(y, x, "│", self.t["rule"])

    def render(self):
        out = []
        for row in self.rows:
            cur_f = cur_b = cur_bold = None
            buf = []
            for ch, cf, cb, b in row:
                if (cf, cb, b) != (cur_f, cur_b, cur_bold):
                    buf.append(RESET + (BOLD if b else "") + fg(cf) + bg(cb))
                    cur_f, cur_b, cur_bold = cf, cb, b
                buf.append(ch)
            buf.append(RESET)
            out.append("".join(buf))
        return "\n".join(out)


def draw_chrome(c, active_idx, right_whisper="▲ 2 BLOCKED  [Alt+A]", interactor=None):
    t = c.t
    # Row 0: Whisper / room bar
    c.fill(0, 0, COLS, t["bar_bg"])
    rooms = [
        ("F1", "DESK"),
        ("F2", "TERM"),
        ("F3", "TRANSCRIPT"),
        ("F4", "LISTENER"),
        ("F5", "NOTEBOOK"),
        ("F6", "FIELD"),
    ]
    x = 1
    for i, (k, name) in enumerate(rooms):
        if i == active_idx:
            c.fill(0, x, len(k) + len(name) + 3, t["bg_sel"])
            c.put(0, x + 1, k, t["cyan"], t["bg_sel"], True)
            c.put(0, x + 1 + len(k) + 1, name, t["fg"], t["bg_sel"], True)
        else:
            c.put(0, x + 1, k, t["dim"], t["bar_bg"])
            c.put(0, x + 1 + len(k) + 1, name, t["dim"], t["bar_bg"])
        x += len(k) + len(name) + 4

    sys_str = "ts:ok  wifi:86%  BAT 78%  21:42"
    c.put(0, COLS - len(sys_str) - 1, sys_str, t["dim"], t["bar_bg"])
    if right_whisper:
        wx = COLS - len(sys_str) - len(right_whisper) - 4
        c.put(0, wx, right_whisper, t["amber"], t["bar_bg"], True)

    # Row 36: Interactor / keybar
    c.fill(ROWS - 1, 0, COLS, t["bar_bg"])
    if interactor:
        c.put(ROWS - 1, 1, interactor, t["fg"], t["bar_bg"])
    else:
        c.put(ROWS - 1, 1, "λ>", t["cyan"], t["bar_bg"], True)
        c.put(
            ROWS - 1,
            4,
            ": interactor   g jump   a next-blocked   n new-agent   F8 sizing   F9 theme   ? keys",
            t["dim"],
            t["bar_bg"],
        )


def render_desk(theme):
    c = Canvas(theme)
    t = c.t
    draw_chrome(c, 0)

    # Left pane: 52 cols, Right pane: 75 cols
    split = 52
    c.vline(split, 1, ROWS - 1)

    c.put(2, 2, "ATTENTION & FLEET", t["dim"], bold=True)
    c.put(2, 30, "3 hosts · 6 agents", t["dim"])
    c.hline(3, 1, split - 1)

    # Highlighted agent row
    agents = [
        ("a", "▲", "amber", "claude", "lilac-os", "steam-machine1", "ASK", "2m", True),
        ("s", "▲", "amber", "codex", "side2", "steam-machine1", "ASK", "5m", False),
        ("d", "●", "green", "agy", "cadrlet", "steam-machine1", "RUN", "14s", False),
        ("f", "●", "green", "claude", "glittersmash", "bazzite", "RUN", "1m", False),
        ("h", "○", "dim", "codex", "switchyard", "chungus2", "IDLE", "19m", False),
        ("j", "✓", "dim", "shell", "homelab", "chungus2", "EXIT", "41m", False),
    ]
    y = 5
    for tag, glyph, col, harness, space, host, badge, age, sel in agents:
        row_bg = t["bg_sel"] if sel else t["bg"]
        c.fill(y, 1, split - 1, row_bg)
        c.fill(y + 1, 1, split - 1, row_bg)
        c.put(y, 2, f" {tag} ", t["tag_fg"], t["tag_bg"], True)
        c.put(y, 6, glyph, t[col], row_bg, True)
        c.put(y, 8, f"{harness:<7}", t["fg"], row_bg, sel)
        c.put(y, 16, f"{space:<15}", t["cyan"] if sel else t["fg"], row_bg, sel)
        c.put(y, split - 10, f"{badge:>4} {age:>3}", t[col], row_bg, col == "amber")
        c.put(y + 1, 8, f"@{host}", t["dim"], row_bg)
        y += 3

    c.hline(24, 1, split - 1)
    c.put(25, 2, "HOSTS (side2.phone.v1)", t["dim"], bold=True)
    hosts = [
        ("●", "green", "steam-machine1", "ws://100.64.0.12:8782", "3ms"),
        ("●", "green", "chungus2", "ws://100.64.0.14:8782", "6ms"),
        ("●", "green", "bazzite", "ws://100.64.0.19:8782", "11ms"),
    ]
    for idx, (g, col, name, url, rtt) in enumerate(hosts):
        ry = 27 + idx * 2
        c.put(ry, 2, g, t[col])
        c.put(ry, 4, f"{name:<16}", t["fg"])
        c.put(ry, 21, url, t["dim"])
        c.put(ry, split - 5, rtt, t["dim"])

    # Right pane: Selected Question / Detail
    rx = split + 3
    c.put(2, rx, "PENDING PROMPT  ·  claude @ steam-machine1 :: lilac-os", t["amber"], bold=True)
    c.put(2, COLS - 16, "epoch 14 · #q9", t["dim"])
    c.hline(3, split + 1, COLS - split - 1)

    c.fill(5, split + 2, COLS - split - 3, t["bg2"])
    c.fill(6, split + 2, COLS - split - 3, t["bg2"])
    c.fill(7, split + 2, COLS - split - 3, t["bg2"])
    c.put(5, rx, "side2_ask_user: Hardware profile image build", t["amber"], t["bg2"], True)
    c.put(6, rx, "Ready to run mkosi for image/hardware (x86_64) or test the", t["fg"], t["bg2"])
    c.put(7, rx, "smaller serial smoke image first? Local RAM budget is tight.", t["fg"], t["bg2"])

    opts = [
        ("1", "Run smoke-qemu-serial first (Recommended)", True),
        ("2", "Build full image/hardware right now", False),
        ("3", "Skip build; only run unit tests (430 checks)", False),
        ("0", "Cancel prompt and attach to terminal", False),
    ]
    oy = 10
    for key, label, rec in opts:
        obg = t["bg_sel"] if rec else t["bg"]
        c.fill(oy, split + 2, COLS - split - 3, obg)
        c.put(oy, rx, f"[{key}]", t["cyan"] if rec else t["amber"], obg, True)
        c.put(oy, rx + 5, label, t["fg"], obg, rec)
        oy += 2

    c.hline(19, split + 1, COLS - split - 1)
    c.put(20, rx, "RECENT TRANSCRIPT (transcript.tail · 128-col reflow)", t["dim"], bold=True)
    lines = [
        ("TOOL", "dim", "read_file  image/hardware/mkosi.conf  (142 lines)"),
        ("ASST", "cyan", "Verified all 8 Generix .so shims and side2d dependencies."),
        ("ASST", "fg", "LDD_MISSING=0 across the hardware rootfs tree. Before kicking"),
        ("ASST", "fg", "off a full mkosi rebuild, do you want the fast serial smoke"),
        ("ASST", "fg", "or the full bare-metal USB image?"),
    ]
    for i, (role, col, text) in enumerate(lines):
        c.put(22 + i * 2, rx, f"{role:<5}", t[col], bold=(role == "ASST"))
        c.put(22 + i * 2, rx + 6, text, t["fg"] if col != "dim" else t["dim"])

    c.put(33, rx, "[1-3] answer now   [Enter] attach F2   [t] transcript F3   [i] inspect", t["dim"])
    return c.render()


def render_terminal(theme):
    c = Canvas(theme)
    t = c.t
    draw_chrome(c, 1, right_whisper="VIEW 128×35 of 160×48 · desktop-primary [F8]", interactor="F2 PASSTHROUGH  ·  all keys -> side2d (terminal.key)   │   F1-F6 rooms  F8 follow-active  F12 cockpit")

    lines = [
        (2, "╭─ claude @ steam-machine1 :: ~/Repos/lilac/lilac-os (main)", t["dim"]),
        (4, "● Read(image/hardware/mkosi.conf)", t["cyan"]),
        (5, "  ⎿  Read 142 lines · verified vulkan-radeon, iwd, seatd, side2d", t["dim"]),
        (7, "● Bash(make test-unit)", t["cyan"]),
        (8, "  ⎿  430/430 unit tests PASSED in 1.84s (0 warnings)", t["green"]),
        (10, "All unit checks and kernel-sync hooks are green. The hardware profile", t["fg"]),
        (11, "is ready for image assembly:", t["fg"]),
        (13, "  • PARTUUID=4c494c41-4300-4000-8000-000000000001 (deterministic live USB)", t["fg"]),
        (14, "  • 8 Generix native .so shims + libsameboy.so -> LDD_MISSING=0", t["fg"]),
        (15, "  • Per-user :side2d and PipeWire/WirePlumber services staged in /etc/skel", t["fg"]),
        (17, "▲ Waiting on side2_ask_user (epoch 14): choose smoke vs full hardware build", t["amber"]),
        (33, "──────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────", t["rule"]),
        (34, "❯ ", t["cyan"]),
    ]
    for y, text, col in lines:
        c.put(y, 1, text, col)
    c.put(34, 3, "█", t["fg"])
    return c.render()


def render_listener(theme):
    c = Canvas(theme)
    t = c.t
    draw_chrome(c, 3, right_whisper="SBCL 2.6.10 · 42/96 MiB")

    c.put(2, 2, "CADRLET LISTENER  (SBCL 2.6.10 · Alpine x86 · glish quasiquote enabled)", t["dim"], bold=True)
    c.hline(3)

    transcript = [
        (5, "λ> ", t["cyan"], "(blocked-agents)", t["fg"]),
        (6, "   ", t["dim"], "(#<SIDE2-AGENT claude@steam-machine1 :lilac-os :BLOCKED>", t["amber"]),
        (7, "   ", t["dim"], " #<SIDE2-AGENT codex@steam-machine1  :side2    :BLOCKED>)", t["amber"]),
        (9, "λ> ", t["cyan"], "(format-table *agents* '(:id :host :space :state :rss))", t["fg"]),
        (10, "   ", t["dim"], "┌────┬────────────────┬──────────────┬─────────┬───────┐", t["rule"]),
        (11, "   ", t["dim"], "│ ID │ HOST           │ SPACE        │ STATE   │ AGE   │", t["dim"]),
        (12, "   ", t["dim"], "├────┼────────────────┼──────────────┼─────────┼───────┤", t["rule"]),
        (13, "   ", t["dim"], "│ #1 │ steam-machine1 │ lilac-os     │ BLOCKED │   2m  │", t["amber"]),
        (14, "   ", t["dim"], "│ #2 │ steam-machine1 │ side2        │ BLOCKED │   5m  │", t["amber"]),
        (15, "   ", t["dim"], "│ #3 │ steam-machine1 │ cadrlet      │ WORKING │  14s  │", t["green"]),
        (16, "   ", t["dim"], "│ #4 │ bazzite        │ glittersmash │ WORKING │   1m  │", t["green"]),
        (17, "   ", t["dim"], "│ #5 │ chungus2       │ switchyard   │ IDLE    │  19m  │", t["dim"]),
        (18, "   ", t["dim"], "└────┴────────────────┴──────────────┴─────────┴───────┘", t["rule"]),
        (20, "λ> ", t["cyan"], "(answer (first (inbox)) 0)   ; => :ANSWERED (epoch 14)", t["fg"]),
        (21, "   ", t["dim"], "=> (:STATUS :ANSWERED :PROMPT-ID \"q9\" :OPTION-INDEX 0)", t["green"]),
        (23, "λ> ", t["cyan"], "(set-theme :paper)           ; instant daylight switch", t["fg"]),
        (24, "   ", t["dim"], "=> :PAPER", t["cyan"]),
        (26, "λ> ", t["cyan"], "█", t["fg"]),
    ]
    for y, pfx, pcol, body, bcol in transcript:
        c.put(y, 2, pfx, pcol, bold=True)
        c.put(y, 5, body, bcol)

    return c.render()


RENDERERS = {
    "desk": render_desk,
    "terminal": render_terminal,
    "listener": render_listener,
}


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--theme", choices=list(THEMES.keys()), default="amber")
    ap.add_argument("--room", choices=list(RENDERERS.keys()) + ["all"], default="desk")
    args = ap.parse_args()

    rooms = list(RENDERERS.keys()) if args.room == "all" else [args.room]
    for idx, r in enumerate(rooms):
        if idx > 0:
            print("\n")
        print(f"=== cadrlet 128×37 preview · room={r} · theme={args.theme} ===")
        print(RENDERERS[r](args.theme))


if __name__ == "__main__":
    main()
