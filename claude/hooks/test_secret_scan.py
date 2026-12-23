"""Run the real hook scripts. Usage: python3 test_secret_scan.py"""

# ruff: noqa: PT009

import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

from secret_scan import REDACT_FILTER

HOOKS = Path(__file__).resolve().parent
FAKE = "fake1234" * 4
SECRET_CONFIG = {
    "model": "opus",
    "env": {"MY_AUTH_TOKEN": FAKE},
    "args": ["--key", "sk-" + FAKE],
}
SAFE_CONFIG = {
    "max_tokens": 4096,
    "apiKey": "${OPENAI_API_KEY}",
    "auth_key": "OPENAI_API_KEY",
    "password": "Enter your password",
    "token": "sk-xxx-...",
    "dependencies": {"js-tokens": "^4.0.0"},
}


class SecretScanTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.secret = self.dir / "secret config.json"
        self.secret.write_text(json.dumps(SECRET_CONFIG))
        (self.dir / "s.json").write_text(json.dumps(SECRET_CONFIG))
        (self.dir / "safe.json").write_text(json.dumps(SAFE_CONFIG))
        (self.dir / "c.jsonc").write_text(f'// note\n{{"token": "{FAKE}",}}')

    def run_hook(self, script, tool, tool_input):
        payload = {"tool_name": tool, "tool_input": tool_input, "cwd": str(self.dir)}
        result = subprocess.run(
            [sys.executable, HOOKS / script],
            input=json.dumps(payload),
            capture_output=True,
            text=True,
            check=False,
        )
        self.assertNotIn(FAKE, result.stdout + result.stderr)
        self.assertNotIn("Traceback", result.stderr)
        return result

    def test_read(self):
        cases = {"secret config.json": 2, "c.jsonc": 2, "safe.json": 0, "none.json": 0}
        for name, code in cases.items():
            with self.subTest(name):
                path = str(self.dir / name)
                result = self.run_hook("validate-files.py", "Read", {"file_path": path})
                self.assertEqual(result.returncode, code, result.stderr)

    def test_bash(self):
        cases = {
            "cat s.json": 2,
            "echo hi\nhead -5 ./s.json": 2,
            "cat < s.json": 2,
            "cat 'secret config.json' | wc -l": 2,
            "cat *.json": 2,
            "jq . s.json": 2,
            "jq '.model' s.json": 0,
            "cat safe.json": 0,
            "cat > s.json": 0,
            "ls s.json": 0,
            "echo it's fine": 0,
        }
        for command, code in cases.items():
            with self.subTest(command):
                result = self.run_hook(
                    "validate-commands.py", "Bash", {"command": command}
                )
                self.assertEqual(result.returncode, code, result.stderr)

    def test_suggested_filter_redacts(self):
        result = subprocess.run(
            ["jq", REDACT_FILTER, self.secret],
            capture_output=True,
            text=True,
            check=True,
        )
        self.assertNotIn(FAKE, result.stdout)
        self.assertEqual(json.loads(result.stdout)["model"], "opus")


if __name__ == "__main__":
    unittest.main()
