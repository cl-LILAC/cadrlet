"""Exercise the Cadrlet adapter against an isolated, authenticated side2d."""
import json
import os
from pathlib import Path
import socket
import subprocess
import tempfile
import time


def main():
    exe = Path(os.environ["SIDE2D"]).resolve(strict=True)
    with tempfile.TemporaryDirectory(prefix="cadrlet-", dir="/tmp") as home:
        env = {k: v for k, v in os.environ.items() if not k.startswith(("SIDE2_", "CADRLET_"))}
        env.update(HOME=home, XDG_CONFIG_HOME=home, XDG_RUNTIME_DIR=home, SIDE2_FLEET_FILE="/dev/null")
        if "SIDE2_FIXTURES" in os.environ:
            env["SIDE2_FIXTURES"] = os.environ["SIDE2_FIXTURES"]
        sock = Path(home) / "ipc"
        with socket.socket() as probe:
            probe.bind(("127.0.0.1", 0))
            port = probe.getsockname()[1]
        tls = []
        help_text = subprocess.check_output([exe, "--help"], stderr=subprocess.STDOUT, env=env)
        if b"--ws-v2-tls-cert" in help_text:
            cert, key = Path(home) / "cert.pem", Path(home) / "key.pem"
            subprocess.run(["openssl", "req", "-x509", "-newkey", "ec", "-pkeyopt",
                            "ec_paramgen_curve:P-256", "-nodes", "-days", "1",
                            "-subj", "/CN=fixture", "-addext", "subjectAltName=IP:127.0.0.1",
                            "-keyout", key, "-out", cert], env=env, check=True, timeout=10)
            env["CADRLET_TEST_CA_FILE"] = str(cert)
            tls = ["--ws-v2-tls", "--ws-v2-tls-cert", cert, "--ws-v2-tls-key", key]
            print("Exercising Cadrlet over verified WSS", flush=True)
        daemon = subprocess.Popen(
            [exe, "--socket", sock, "--state-dir", Path(home) / "state", "--no-holders",
             "--ws-v2-listen", f"127.0.0.1:{port}", *tls], env=env)
        try:
            deadline = time.monotonic() + 10
            while not sock.is_socket():
                if daemon.poll() is not None or time.monotonic() >= deadline:
                    raise RuntimeError("Private side2d failed to start")
                time.sleep(.01)
            # Keep one real session alive across both authenticated connections.
            sid = int(subprocess.check_output(
                [exe, "ctl", "--socket", sock, "term-new", "/bin/cat"], env=env, timeout=10))
            token = json.loads(subprocess.check_output(
                [exe, "ctl", "--socket", sock, "token", "issue", "cadrlet-test",
                 "--scopes", "workspace:read,term:meta,term:read,prompt:read", "--json"], env=env, timeout=10))
            env.update(SIDE2D=str(exe), CADRLET_TEST_SOCKET=str(sock), CADRLET_TEST_PORT=str(port), CADRLET_TEST_TOKEN=token["token"],
                       CADRLET_TEST_TOKEN_ID=token["token_id"], CADRLET_TEST_SESSION=str(sid))
            subprocess.run(["make", "test-128m"], env=env, check=True, timeout=180)
        finally:
            daemon.terminate()
            try:
                daemon.wait(timeout=5)
            except subprocess.TimeoutExpired:
                daemon.kill()
                daemon.wait()


if __name__ == "__main__":
    main()
