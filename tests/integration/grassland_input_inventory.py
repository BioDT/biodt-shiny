"""Measure a prepared location bundle without copying or changing its contents."""

import argparse
from collections import defaultdict
import hashlib
import json
from pathlib import Path


def inventory(root):
    groups = defaultdict(lambda: {"bytes": 0, "files": 0})
    files = []
    for path in sorted(root.rglob("*")):
        if not path.is_file():
            continue
        relative = path.relative_to(root)
        size = path.stat().st_size
        groups[relative.parts[0]]["bytes"] += size
        groups[relative.parts[0]]["files"] += 1
        files.append({
            "path": str(relative), "bytes": size,
            "sha256": hashlib.sha256(path.read_bytes()).hexdigest(),
        })
    return {"bytes": sum(file["bytes"] for file in files), "groups": dict(groups), "files": files}


if __name__ == "__main__":
    parser = argparse.ArgumentParser()
    parser.add_argument("directory", type=Path)
    args = parser.parse_args()
    print(json.dumps(inventory(args.directory), indent=2))
