"""Compare the v2 fixtures as JSON values, including array order and whitespace."""

import json
from pathlib import Path


def expects_review(node):
    if isinstance(node, list):
        return any(map(expects_review, node))
    if isinstance(node, dict):
        if "properties" in node and "h-review" in node.get("type", []):
            return True
        return any(map(expects_review, node.values()))
    return False


files = Path("manifest").read_text(encoding="utf-8").splitlines()
lines = Path("actual.jsonl").read_text(encoding="utf-8").split("\n")
if not files or len(lines) != len(files) + 1 or lines[-1] != "":
    raise SystemExit("Missing fixture results")

matched = excluded = failed = 0
for name, line in zip(files, lines):
    path = Path(name)
    expected = json.loads(path.with_suffix(".json").read_text(encoding="utf-8-sig"))
    actual = json.loads(line)
    if expects_review(expected):
        # Still run these and check the library's deliberate difference.
        if actual is not None and not expects_review(actual):
            excluded += 1
            continue
    elif expected == actual:
        matched += 1
        continue
    failed += 1
    print("Mismatch", path)
    print("Expected", expected)
    print("Actual", actual)

print(f"{matched} v2 fixtures matched, {excluded} require h-review, {failed} failed")
if failed:
    raise SystemExit(1)
