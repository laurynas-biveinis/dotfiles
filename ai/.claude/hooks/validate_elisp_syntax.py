#!/usr/bin/env python3
# pylint: disable=duplicate-code
"""
Claude Code Hook: Elisp Syntax Validator
=========================================
This hook validates Emacs Lisp syntax for Write and Edit operations.
It denies edits that fail Emacs' check-parens. A replacement can proceed
with a warning if the original file also fails the check.
If Emacs cannot check the proposed result, the hook reports why and allows it.
It runs as a PreToolUse hook configured in ai/.claude/settings.json.
"""

import json
import os
import subprocess
import sys

EMACS_TIMEOUT_SECONDS = 5


class ValidatorUnavailable(Exception):
    """Emacs could not complete the syntax check."""


def validate_elisp_syntax(content):
    """Validate Elisp syntax using Emacs' check-parens function."""
    # Create the Emacs batch command
    emacs_cmd = [
        "emacs",
        "-batch",
        "--eval",
        """(progn
             (insert-file-contents "/dev/stdin")
             (emacs-lisp-mode)
             (goto-char (point-min))
             (condition-case err
                 (progn
                   (check-parens)
                   (message "SYNTAX_OK"))
                 (error
                   (message "SYNTAX_ERROR: %s" err)
                   (kill-emacs 1))))""",
    ]

    try:
        result = subprocess.run(
            emacs_cmd,
            input=content,
            capture_output=True,
            text=True,
            timeout=EMACS_TIMEOUT_SECONDS,
            check=False,
        )
    except subprocess.TimeoutExpired as e:
        raise ValidatorUnavailable(
            f"Emacs timed out after {EMACS_TIMEOUT_SECONDS} seconds"
        ) from e
    except (OSError, UnicodeError) as e:
        raise ValidatorUnavailable(str(e)) from e

    messages = result.stderr.splitlines()
    if result.returncode == 0 and "SYNTAX_OK" in messages:
        return True, None
    for message in messages:
        if message.startswith("SYNTAX_ERROR:"):
            return False, message.removeprefix("SYNTAX_ERROR:").strip()
    raise ValidatorUnavailable(
        result.stderr.strip()
        or f"Emacs exited with status {result.returncode} without a result"
    )


def get_resulting_content(tool_name, tool_input, current_content):
    """Return the file content that the Write or Edit call would produce."""
    if tool_name == "Write":
        # For Write tool, the content is directly provided
        return tool_input.get("content", "")

    if tool_name == "Edit":
        old_string = tool_input.get("old_string", "")
        new_string = tool_input.get("new_string", "")
        if not old_string:  # File creation
            return new_string
        if tool_input.get("replace_all", False):
            return current_content.replace(old_string, new_string)
        if old_string not in current_content:
            raise ValueError("Could not find old_string in content")
        return current_content.replace(old_string, new_string, 1)

    raise ValueError(f"Unexpected tool name: {tool_name}")


def was_already_unbalanced(content):
    """Only a confirmed pre-existing imbalance overrides a denial."""
    try:
        is_valid, _ = validate_elisp_syntax(content)
    except ValidatorUnavailable:
        return False
    return not is_valid


def main():
    """Entry point for the Elisp syntax validation hook."""
    try:
        input_data = json.load(sys.stdin)
    except ValueError as e:
        print(f"Error: Invalid JSON input: {e}", file=sys.stderr)
        sys.exit(1)

    tool_name = input_data.get("tool_name", "")
    tool_input = input_data.get("tool_input", {})
    file_path = tool_input.get("file_path", "")

    # Check if this is an Elisp file
    if not file_path.endswith(".el"):
        # Not an Elisp file, allow the edit
        sys.exit(0)

    # Read current file content if it exists
    current_content = ""
    if os.path.exists(file_path):
        try:
            with open(file_path, "r", encoding="utf-8") as f:
                current_content = f.read()
        except (OSError, UnicodeDecodeError):
            # If we can't read the file, allow the edit
            # Claude will handle the actual file operation errors
            sys.exit(0)

    try:
        resulting_content = get_resulting_content(
            tool_name, tool_input, current_content
        )
    except ValueError:
        # If we can't apply the edit, let Claude handle it
        sys.exit(0)

    try:
        is_valid, error_msg = validate_elisp_syntax(resulting_content)
    except ValidatorUnavailable as e:
        print(f"Elisp syntax check skipped: {e}", file=sys.stderr)
        # Exit code 1 is non-blocking: the edit proceeds and stderr reaches the user
        sys.exit(1)

    if not is_valid:
        # Only a replacement can inherit an imbalance; whole-file content cannot
        if tool_input.get("old_string") and was_already_unbalanced(current_content):
            notice = (
                f"{file_path} was already unbalanced, and this edit leaves it "
                f"unbalanced. Emacs check-parens reported: {error_msg}."
            )
            # No permissionDecision: the edit goes through the normal permission flow
            output = {
                "systemMessage": notice,
                "hookSpecificOutput": {
                    "hookEventName": "PreToolUse",
                    "additionalContext": notice,
                },
            }
        else:
            output = {
                "hookSpecificOutput": {
                    "hookEventName": "PreToolUse",
                    "permissionDecision": "deny",
                    "permissionDecisionReason": (
                        f"Blocked: This edit would create invalid Elisp syntax. "
                        f"Emacs check-parens reported: {error_msg}. "
                        f"Please ensure all parentheses, brackets, and quotes are "
                        f"balanced. Try again using Edit/Write tools. "
                        f"DO NOT attempt to make the same edit through any shell "
                        f"command (sed, awk, etc.)."
                    ),
                }
            }
        print(json.dumps(output))
        sys.exit(0)

    # Allow the edit
    sys.exit(0)


if __name__ == "__main__":
    main()
