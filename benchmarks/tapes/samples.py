"""Generate trusted, fully collected checkpoints without a server, secrets or network."""

import base64
import random
import subprocess
import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
WISP = ROOT / "core/zig-out/bin/wisp"


def drive(source, target, form):
    return subprocess.check_output(
        [WISP, "drive", source, target], input=form + "\n", text=True
    ).strip()


def samples(directory):
    directory.mkdir(exist_ok=True, parents=True)

    def boot(name, files, start):
        code = "\n".join((ROOT / "web" / file).read_text() for file in files)
        path = directory / (name + ".tape")
        drive(
            "-",
            path,
            f"(do (set-symbol-function! 'print (fn (x &optional stream) x))\n{code}\n{start})",
        )
        return path

    boot("core", [], "(vector 0)")
    boot("press", ["press/press.wisp"], "(start-press 3379)")
    boot("agent", ["agent/agent.wisp"], "(do (open-desk) (resume-desk :delegate 1))")
    town = boot(
        "town",
        ["town/room.wisp", "press/press.wisp", "town/edition.wisp"],
        "(do (defun room-main () (edition 86400)) (room-start #'room-main))",
    )
    edition = directory / "edition.tape"
    reply = drive(town, edition, "(room-turn 0 1 3379)")
    if not reply.startswith("#<0 86400 2 4 3379 0 0 1 2 1 2 3 1 2 3>"):
        raise ValueError(reply)
    drive(edition, directory / "order.tape", "(room-turn 0 2 3)")
    text = base64.b64encode(random.Random(8238).randbytes(256 * 1024)).decode()
    drive(
        edition, directory / "noise.tape", f'(do (defvar *blob* "{text}") (vector 0))'
    )
    code = (HERE / "population.wisp").read_text()
    for n, artists in [(1024, "nil"), (32768, "nil"), (256, "t"), (2048, "t")]:
        name = "wait" if artists == "nil" else "art"
        drive(
            edition,
            directory / f"{name}{n}.tape",
            f"(do {code}\n(grow 1 {n} {artists}))",
        )


if __name__ == "__main__":
    samples(Path(sys.argv[1]))
