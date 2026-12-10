#!/usr/bin/env python3
"""Build a JSON index from Quarto project posts' YAML front matter.

Run from the Quarto website root:
    python assets/scripts/python/build_project_index.py
Or specify paths:
    python assets/scripts/python/build_project_index.py --posts projects/posts --output projects/projects.json

Requires PyYAML: python -m pip install pyyaml
"""
import argparse
import json
import re
import sys
from pathlib import Path

import yaml

FIELDS = ("prog_lang", "doc_lang", "use_case", "product", "domain",
          "data_source", "post_type", "ml_type", "depth", "tools",
          "r_pkgs", "py_pkgs", "categories")


def as_list(value):
    if value is None:
        return []
    if isinstance(value, list):
        return [str(v).strip() for v in value if v is not None and str(v).strip()]
    return [str(value).strip()] if str(value).strip() else []


def front_matter(path):
    text = path.read_text(encoding="utf-8-sig")
    match = re.match(r"\A---[ \t]*\r?\n(.*?)\r?\n---[ \t]*(?:\r?\n|\Z)", text, re.S)
    if not match:
        raise ValueError("Missing or unclosed YAML front matter")
    metadata = yaml.safe_load(match.group(1))
    if not isinstance(metadata, dict):
        raise ValueError("YAML front matter is not a mapping")
    return metadata


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--posts", type=Path, default=Path("projects/posts"), help="Project posts directory (relative to website root)")
    parser.add_argument("--output", type=Path, default=Path("projects/projects.json"))
    parser.add_argument("--recursive", action="store_true", help="Include nested post directories")
    args = parser.parse_args()
    if not args.posts.is_dir():
        parser.error(f"Posts directory not found: {args.posts}. Run from the website root or pass --posts.")

    files = sorted(args.posts.rglob("*.qmd") if args.recursive else args.posts.glob("*.qmd"))
    projects = []
    errors = []
    for path in files:
        if path.name.lower() == "index.qmd":
            continue
        try:
            meta = front_matter(path)
            if meta.get("draft") is True or meta.get("listing") is False:
                continue
            if not meta.get("title"):
                raise ValueError("Missing title")
            # Quarto's default output is the source path with .html extension.
            # If a post uses custom output-file, inspect that post separately.
            output_file = meta.get("output-file")
            if output_file and ("/" in str(output_file) or "\\" in str(output_file)):
                raise ValueError("Custom output-file contains directories; verify URL manually")
            url_path = path.with_name(str(output_file)) if output_file else path.with_suffix(".html")
            item = {
                "title": str(meta["title"]),
                "description": str(meta.get("description") or ""),
                "url": url_path.relative_to(Path("projects")).as_posix(),
                "date": str(meta.get("date") or ""),
                "image": str(meta.get("image") or ""),
            }
            for field in FIELDS:
                item[field] = sorted(set(as_list(meta.get(field))), key=str.casefold)
            projects.append(item)
        except (OSError, ValueError, yaml.YAMLError) as exc:
            errors.append(f"{path}: {exc}")

    projects.sort(key=lambda p: (p["date"], p["title"].casefold()), reverse=True)
    if errors:
        print("ERROR: Some posts could not be indexed. No output written:", file=sys.stderr)
        for err in errors:
            print(" - " + err, file=sys.stderr)
        return 1
    if not projects:
        print("ERROR: No eligible project posts found; no output written.", file=sys.stderr)
        return 1
    args.output.parent.mkdir(parents=True, exist_ok=True)
    args.output.write_text(json.dumps(projects, ensure_ascii=False, indent=2) + "\n", encoding="utf-8")
    print(f"Wrote {len(projects)} projects to {args.output}")
    for project in projects:
        print(f"  {project['title']} -> {project['url']}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())

