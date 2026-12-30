#!/usr/bin/env python3
"""从仓库权威文档生成 mdBook 章节（单一事实来源，避免复制副本）。

用法：python tools/build_book.py

把 README.md / AGENTS.md / docs/*.md / CHANGELOG.md 复制到 book/src/generated/，
并把仓库内相对链接重写为指向 GitHub main 分支的绝对链接，避免 mdBook 内死链。
生成目录由 .gitignore 忽略；CI 与本地都用同一脚本构建。
"""

from __future__ import annotations

import re
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
OUT = ROOT / "book" / "src" / "generated"
BASE_URL = "https://github.com/zzzdong/evalit/blob/main"

CHAPTERS = [
    ("README.md", "readme.md"),
    ("docs/LANGUAGE.md", "language.md"),
    ("AGENTS.md", "agents.md"),
    ("docs/README.md", "docs-index.md"),
    ("docs/ASYNC-DESIGN.md", "async-design.md"),
    ("docs/GC-DESIGN.md", "gc-design.md"),
    ("docs/TESTING.md", "testing.md"),
    ("docs/TODO.md", "todo.md"),
    ("CHANGELOG.md", "changelog.md"),
]

LINK = re.compile(r"(!?)\[([^\]]*)\]\(([^)]+)\)")


def rewrite_links(text: str, source: Path) -> str:
    in_fence = False
    lines: list[str] = []
    for line in text.splitlines():
        if line.lstrip().startswith("```"):
            in_fence = not in_fence
            lines.append(line)
            continue
        if in_fence:
            lines.append(line)
            continue

        def replace(match: re.Match[str]) -> str:
            bang, label, target = match.group(1), match.group(2), match.group(3)
            if bang or target.startswith(("http://", "https://", "mailto:")):
                return match.group(0)
            path, sep, anchor = target.partition("#")
            if not path:
                return match.group(0)
            candidate = (ROOT / source.parent / path).resolve()
            try:
                rel = candidate.relative_to(ROOT).as_posix()
            except ValueError:
                return match.group(0)
            if candidate.is_file():
                rewritten = f"{BASE_URL}/{rel}"
            elif candidate.is_dir():
                rewritten = f"{BASE_URL.replace('/blob/', '/tree/')}/{rel}"
            else:
                return match.group(0)
            return f"[{label}]({rewritten}{sep}{anchor})"

        lines.append(LINK.sub(replace, line))
    return "\n".join(lines) + "\n"


def main() -> None:
    OUT.mkdir(parents=True, exist_ok=True)
    for source_rel, dest_name in CHAPTERS:
        source = ROOT / source_rel
        if not source.is_file():
            raise SystemExit(f"缺少权威文档: {source_rel}")
        text = source.read_text(encoding="utf-8")
        body = rewrite_links(text, source)
        note = (
            "> 本页由 `tools/build_book.py` 从 "
            f"[`{source_rel}`]({BASE_URL}/{source_rel}) 自动生成，请勿直接编辑。\n\n"
        )
        dest = OUT / dest_name
        with dest.open("w", encoding="utf-8", newline="\n") as f:
            f.write(note + body)
        print(f"generated {dest.relative_to(ROOT).as_posix()} <- {source_rel}")


if __name__ == "__main__":
    main()
