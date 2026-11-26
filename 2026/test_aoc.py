import shutil
import subprocess
import sys
from pathlib import Path
from tempfile import TemporaryDirectory


def test_runner():
    with TemporaryDirectory() as directory:
        cwd = Path(directory)
        root = cwd / "2026"
        inputs = root / "inputs"
        inputs.mkdir(parents=True)
        runner = root / "aoc.py"
        shutil.copyfile(Path(__file__).with_name("aoc.py"), runner)
        (root / "1.py").write_text(
            "print('solver log')\ndef solve2(text): return repr(text)\n",
            encoding="utf-8",
        )
        (inputs / "1.txt").write_text("real", encoding="utf-8")
        sample = "  café\r\n\n"
        (inputs / "1-example-2.txt").write_bytes(sample.encode("utf-8"))

        def run(*args):
            return subprocess.run(
                [sys.executable, str(runner), "1", "2", *args],
                cwd=cwd,
                capture_output=True,
                text=True,
            )

        real = run()
        assert (real.returncode, real.stdout) == (0, "Answer: 'real'\n"), real
        example = run("--example", "2", "--expect", repr(sample))
        assert (example.returncode, example.stdout) == (
            0,
            "Example 2 passed.\n",
        ), example
        mismatch = run("--example", "2", "--expect", repr(sample) + " ")
        assert mismatch.returncode != 0 and "expected" in mismatch.stderr, mismatch
        missing = run("--example", "3", "--expect", "'real'")
        assert missing.returncode != 0 and "1-example-3.txt" in missing.stderr, missing
        unpaired = run("--example", "2")
        assert unpaired.returncode == 2 and "used together" in unpaired.stderr, unpaired


if __name__ == "__main__":
    test_runner()
