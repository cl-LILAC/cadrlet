# cadrlet — Operational Reference

Detailed runtime behavior for Wi-Fi management, unsaved notes and reconnect handling, terminal input, and background worker execution in `cadrlet`.

## Wi-Fi

After login, press `F6` then `w`, or click **[w] Wi-Fi**. The panel scans in the background. Use `Tab` to switch adapters and `r` to scan again. The active connection appears first, followed by saved networks (`✓`), then other networks by signal strength. `iwd` reports personal security as `PSK`; NetworkManager can also identify `WPA2` and `WPA3`.

- Select a row with the arrow keys, `j`/`k`, scroll wheel, or click. Press `Enter` or click **Connect**. Saved and open networks connect directly.
- For a new personal network, type or paste the passphrase. `Ctrl+U` clears the field, `Enter` submits, and `Esc` cancels.
- `d` disconnects the current adapter. `x` or `Delete` forgets the selected profile after confirming with `y`. `Esc` closes the panel while any submitted operation continues in the background.

Cadrlet uses `iwctl` (`iwd`) first, then `nmcli` (NetworkManager). Both require `timeout` and the logged-in user's normal network permissions. The PAM greeter shows link telemetry only. Enterprise networks require a preconfigured profile.

Cadrlet masks passphrase input, clears its buffers, and sends passphrases over a pipe—never through command arguments, logs, or files. **`iwd` can save a passphrase on disk in its own profile** according to system policy. For a new protected network on NetworkManager, Cadrlet uses a temporary profile and asks for the passphrase again on reconnect.

Run `cadrlet --demo` to try the Wi-Fi panel offline (the simulated Guest network accepts `starlight`).

## Notes & Reconnects

- Reloading, opening another note, creating a note, or exiting with unsaved changes prompts for **Save**, **Discard**, or **Cancel**. A failed save retains the buffer.
- When the main loop unwinds with unsaved edits, Cadrlet writes a private Markdown draft under `$XDG_STATE_HOME/cadrlet/` (default `~/.local/state/cadrlet/`) and prints its path. A forced kill or power loss cannot run this handler.
- Cadrlet gives the entire endpoint list four seconds per connection attempt. The UI remains interactive while resolving, dialing, and waiting for the WebSocket upgrade.
- In Desk (`F1`), `o` cancels a pending attempt and pauses automatic retries until a manual reconnect. Letter keys remain bound to the editor and listener in their respective rooms.
- Automatic retries use jittered exponential backoff capped at 30 seconds. A single worker owns connection setup; if the system resolver is still returning after cancellation, a new dial waits for it without blocking the UI.

## Terminal Input

- `F11` passes the very next key directly to the attached terminal, including room shortcuts.
- Keyboard input can span reads; a standalone `Esc` waits up to 50 ms.
- Bracketed paste sends a single `terminal.paste` request with no extra Return, inserts text in the listener without executing it, or inserts into the notebook in insert mode as one undoable edit. Pastes larger than 256 KiB are discarded.
- A full send queue pauses terminal input and holds the rejected key, a burst of up to 4,096 printable characters, or a paste in memory. Press `F12` then **`r`** to retry on the same session and connection, or `F12` then **`d`** to discard. Uncertain writes are never replayed automatically.

## Background & Interactive Work

- Automatic Switchyard reads run on a worker thread, and the UI discards replies for views it has already left.
- A remote note save preserves edits made while the save was in flight; the subsequent save uses the acknowledged revision. Note writes are serialized and never retried automatically.
- Ordinary `F4` shell commands run without blocking navigation or typing the next command; press `Enter` after the first command finishes to submit the next line.
- Commands that evaluate live Lisp (including `glish` interpolation) run on the UI thread because they can mutate the running application. `Ctrl+O` hands the TTY to an interactive `glish -l` shell until it exits.
