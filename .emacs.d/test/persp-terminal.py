"""Exercise real terminal clients on a disposable Emacs daemon."""
import os
from pathlib import Path
import pty
import subprocess
import termios
import time

root = Path(__file__).resolve().parents[1]
name = f"persp-test-{os.getpid()}"
client = ["emacsclient", "-s", name]
masters = []
os.environ["TERM"] = "xterm-256color"


def evaluate(form):
    return subprocess.check_output(client + ["-e", form], text=True, timeout=5).strip()


def wait_for(form):
    for _ in range(50):
        if evaluate(form) == "t":
            return
        time.sleep(0.05)
    raise AssertionError((form, evaluate("(list my/persp-tty-owner (frame-list) my/persp-tty-session)")[:500]))


def connect(columns=120):
    pid, fd = pty.fork()
    if not pid:
        termios.tcsetwinsize(0, (32, columns))
        os.execvp(client[0], client + ["-t"])
    masters.append(fd)
    wait_for("(eq (frame-live-p my/persp-tty-owner) t)")
    return fd


def close(fd, abrupt=False):
    if not abrupt:
        os.write(fd, b"\x18\x03")
        wait_for("(not (frame-live-p my/persp-tty-owner))")
    os.close(fd)
    masters.remove(fd)
    wait_for("(and (= 1 (length (frame-list))) (not (frame-live-p my/persp-tty-owner)))")
    assert evaluate("(and my/persp-tty-session t)") == "t"


def workspace(form):
    return evaluate(f"(with-selected-frame my/persp-tty-owner {form})")


subprocess.run(["emacs", "-Q", f"--daemon={name}", "-L",
                str(next((root / "elpa").glob("perspective-*"))),
                "--eval", "(progn (setq persp-mode-prefix-key (kbd \"C-c M-p\")) (require 'perspective) (persp-mode 1))",
                "-l", str(root / "modules/persp-terminal.el")], check=True, timeout=10)
try:
    terminal = connect()
    workspace("""(progn
      (switch-to-buffer (get-buffer-create "*main-test*"))
      (persp-switch "work")
      (switch-to-buffer (get-buffer-create "*agent-test*"))
      (persp-add-buffer (get-buffer-create "*hidden-test*"))
      (set-window-buffer (split-window-right) (get-buffer-create "*right-test*"))
      (defvar test-original (get-buffer "*agent-test*")))""")
    workspace("(defvar test-primary (selected-frame))")
    extra = connect()
    wait_for("(= (length (frame-list)) 3)")
    assert evaluate("(eq test-primary my/persp-tty-owner)") == "t"
    os.write(extra, b"\x18\x03")
    wait_for("(= (length (frame-list)) 2)")
    os.close(extra)
    masters.remove(extra)
    for abrupt in (True, False, True):
        workspace("""(display-buffer-in-side-window
            (get-buffer-create " *which-key*") '((side . bottom)))""")
        wait_for("(with-selected-frame my/persp-tty-owner (= 3 (length (window-list))))")
        close(terminal, abrupt)
        terminal = connect(96 if abrupt else 120)
        result = workspace("""(list (persp-current-name)
          (eq test-original (window-buffer)) (length (window-list))
          (buffer-name (window-buffer (next-window)))
          (and (memq (get-buffer "*hidden-test*") (persp-current-buffers)) t))""")
        print("abrupt" if abrupt else "normal", result)
        assert result.split() == ['("work"', 't', '2', '"*right-test*"', 't)']
        assert workspace('(progn (persp-switch "main") (buffer-name (window-buffer)))') == '"*main-test*"'
        workspace('(persp-switch "work")')
finally:
    evaluate("(kill-emacs)")
    for master in masters:
        os.close(master)
