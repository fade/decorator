"""Check local Org links, linked headings, and source-block pairs."""
from pathlib import Path
import re
import sys

root = Path(__file__).resolve().parent.parent
files = [root / "README.org", root / "SQLITE-MIGRATION-PLAN.org"]
files.extend(sorted((root / "docs").glob("*.org")))
errors = []
for path in files:
    text = path.read_text(encoding="utf-8")
    for target in re.findall(r"\[\[file:([^\]]+)", text):
        name, _, heading = target.partition("::*")
        destination = (path.parent / name).resolve()
        if not destination.exists():
            errors.append(f"{path.relative_to(root)}: missing {target}")
        elif heading and not re.search(
            r"^\*+\s+" + re.escape(heading) + r"\s*$",
            destination.read_text(encoding="utf-8"), re.MULTILINE | re.IGNORECASE,
        ):
            errors.append(f"{path.relative_to(root)}: missing heading {target}")
    begins = len(re.findall(r"^#\+begin_src\b", text, re.MULTILINE | re.IGNORECASE))
    ends = len(re.findall(r"^#\+end_src\b", text, re.MULTILINE | re.IGNORECASE))
    if begins != ends:
        errors.append(f"{path.relative_to(root)}: unmatched source blocks")

for error in errors:
    print(error, file=sys.stderr)
if errors:
    sys.exit(1)
print(f"Checked {len(files)} Org files: local links and source blocks pass.")
