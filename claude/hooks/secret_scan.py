"""
Detect literal credentials in JSON config files.
Shared by validate-files.py (Read) and validate-commands.py (Bash).
"""

# ruff: noqa: S105

import re
import shlex
from pathlib import Path

JSON_SUFFIXES = {".json", ".jsonc", ".json5"}

# Both patterns are also embedded in a jq filter, so they must not contain
# quotes or backslashes.
SECRET_KEY = (
    "(token|secret|password|passwd|credential|authorization"
    "|(api|auth|access|private|secret)[_-]?key)$"
)
SECRET_VALUE = (
    "(sk-[A-Za-z0-9_-]{16}|gh[pousr]_[A-Za-z0-9]{20}|github_pat_[A-Za-z0-9_]{20}"
    "|xox[abprs]-[A-Za-z0-9-]{10}|AKIA[A-Z0-9]{16}|AIza[A-Za-z0-9_-]{30}"
    "|Bearer +[A-Za-z0-9._~+/-]{16})"
)

# Matching text instead of parsing also covers JSON with comments.
STRING_PAIR = re.compile(r'"((?:[^"\\]|\\.)*)"\s*:\s*"((?:[^"\\]|\\.)*)"')

# References such as ${TOKEN}, {env:TOKEN}, <token>, sk-xxx-... or OPENAI_API_KEY.
PLACEHOLDER = re.compile(r"[$<{].*|.*\.\.\.|[A-Z][A-Z0-9_]*")

REDACT_FILTER = (
    f'walk(if type == "string" and test("{SECRET_VALUE}") then "REDACTED" '
    'elif type == "object" then with_entries('
    f'if (.value | type) == "string" and (.key | test("{SECRET_KEY}"; "i")) '
    'then .value = "REDACTED" else . end) else . end)'
)

READERS = {
    "cat", "bat", "head", "tail", "less", "more", "nl", "strings",
    "grep", "egrep", "rg", "sed", "awk",
}  # fmt: skip


def looks_literal(value: str) -> bool:
    """Tell a real credential from a placeholder, UI label or short word."""
    return (
        len(value) >= 8
        and not re.search(r"\s", value)
        and not value.isalpha()
        and not PLACEHOLDER.fullmatch(value)
    )


def find_secrets(path: Path) -> list[str]:
    """Return the names of keys that hold credentials, never their values."""
    if path.suffix.lower() not in JSON_SUFFIXES or not path.is_file():
        return []
    try:
        text = path.read_text(encoding="utf-8", errors="replace")
    except OSError:
        return []  # The tool call cannot read it either

    keys = {
        key
        for key, value in STRING_PAIR.findall(text)
        if re.search(SECRET_VALUE, value)
        or (re.search(SECRET_KEY, key, re.IGNORECASE) and looks_literal(value))
    }
    if not keys and re.search(SECRET_VALUE, text):
        keys.add("(unnamed value)")
    return sorted(keys)


def check_file(path: Path) -> list[str]:
    """Return a block message if the file holds credentials."""
    keys = find_secrets(path)
    if not keys:
        return []
    return [
        f"{path} contains credentials in: {', '.join(keys)}. "
        "Read a redacted copy instead:\n"
        f"jq '{REDACT_FILTER}' {shlex.quote(str(path))}"
    ]


def check_command(command: str, cwd: str) -> list[str]:
    """Check JSON files that a command would print unredacted."""
    lexer = shlex.shlex(command, posix=True, punctuation_chars=True)
    lexer.whitespace_split = True
    try:
        words = list(lexer)
    except ValueError:  # Unbalanced quotes, e.g. in a heredoc body
        words = command.split()

    issues = []
    printing = False
    in_jq = False
    for word in words:
        name = Path(word).name
        if set(word) <= set("();|&>"):
            printing = in_jq = False
        elif name in READERS:
            printing = True
        elif name == "jq":
            printing, in_jq = False, True
        elif in_jq and word == ".":
            printing = True  # The identity filter prints the whole file
        elif printing and Path(word).suffix.lower() in JSON_SUFFIXES:
            path = Path(cwd) / Path(word).expanduser()
            paths = path.parent.glob(path.name) if "*" in path.name else [path]
            for match in paths:
                issues.extend(check_file(match))
    return issues
