#!/usr/bin/env python3
"""Remove audited, unread JSON keys without reserializing the surrounding files."""

import argparse
import re
from pathlib import Path


# Keep this table in sync with the matching schema, editor and documentation removals.
GROUPS = {
    "animation": ("animation_set", "original_duration", "requires_sheath_weapon"),
    "model": ("local_transform", "shadow_casting_mode", "pivot_offset", "socket"),
    "quest": ("assignee",),
    "presentation": (
        "colors",
        "text_color",
        "text_over_color",
        "theme_color",
        "detection",
        "show_vfx",
    ),
    "status": (),
}
REMOVE_FILES = {"status": ("status/health-regen.status.json",)}
KEY_LINE = re.compile(r'^(\s*)"([^"\\]+)"\s*:\s*')


def value_end(lines: list[str], start: int) -> int:
    """Return the last line of a JSON value beginning on ``start``."""
    text = "".join(lines[start:])
    depth = 0
    in_string = False
    escaped = False
    began = False
    for offset, char in enumerate(text):
        if in_string:
            if escaped:
                escaped = False
            elif char == "\\":
                escaped = True
            elif char == '"':
                in_string = False
            continue
        if char == '"':
            in_string = True
        elif char in "{[":
            depth += 1
            began = True
        elif char in "}]":
            depth -= 1
            if began and depth == 0:
                return start + text[: offset + 1].count("\n")
        elif char == "," and not began:
            return start + text[:offset].count("\n")
        elif char == "\n" and not began:
            return start + text[:offset].count("\n")
    return len(lines) - 1


def remove_keys(path: Path, keys: set[str]) -> bool:
    original = path.read_text()
    lines = original.splitlines(keepends=True)
    remove: set[int] = set()
    index = 0
    while index < len(lines):
        match = KEY_LINE.match(lines[index])
        if not match or match.group(2) not in keys:
            index += 1
            continue
        end = value_end(lines, index)
        # The delimiter after a value is part of the key's source span. Keeping it
        # leaves the previous property delimiter in place for the next property.
        for line_number in range(index, end + 1):
            remove.add(line_number)
        index = end + 1

    if not remove:
        return False
    kept = [line for line_number, line in enumerate(lines) if line_number not in remove]

    # A removed final member leaves a dangling comma on the previous member.
    for index in range(len(kept) - 1):
        if kept[index].rstrip().endswith(",") and kept[index + 1].lstrip().startswith("}"):
            kept[index] = re.sub(r",(\s*)$", r"\1", kept[index])
    updated = "".join(kept)
    if updated != original:
        path.write_text(updated)
        return True
    return False


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--group", choices=("all", *GROUPS), default="all")
    args = parser.parse_args()
    root = Path(__file__).resolve().parents[1]
    config = root / "fey-data.config"
    json_path = next(
        line.split("=", 1)[1].strip().strip('"')
        for line in config.read_text().splitlines()
        if line.strip().startswith("json_path =")
    )
    data_dir = (root / json_path).resolve()
    if not data_dir.exists():
        sibling = root.parent.parent / "fey-rs" / root.name / "data" / "json"
        if sibling.exists():
            data_dir = sibling
    groups = GROUPS if args.group == "all" else {args.group: GROUPS[args.group]}
    total = 0
    for group, names in groups.items():
        keys = set(names)
        for path in sorted(data_dir.rglob("*.json")):
            if remove_keys(path, keys):
                total += 1
        for relative in REMOVE_FILES.get(group, ()):
            (data_dir / relative).unlink(missing_ok=True)
    print(f"Updated {total} JSON files in {data_dir}")


if __name__ == "__main__":
    main()
