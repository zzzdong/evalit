#!/usr/bin/env bash
# 从 artifact.jsonl 汇总通过率，写入 README.md `<!-- doc-numbers -->` 标记间
# 格式：**XX.XX%**（passed / 执行 total；跳过 skipped；DATE 基线，护栏预算）
#
# 用法：
#   ./tools/gen_doc_numbers.sh [artifact.jsonl] [README.md]
# 默认读取 artifact.jsonl，写入 README.md

set -euo pipefail

ARTIFACT_FILE="${1:-artifact.jsonl}"
README_FILE="${2:-README.md}"

if [[ ! -f "$ARTIFACT_FILE" ]]; then
    echo "错误：找不到 artifact 文件：$ARTIFACT_FILE" >&2
    exit 1
fi

# 统计总数、通过数、跳过数
total=0
passed=0
skipped=0

while IFS= read -r line; do
    line=$(echo "$line" | sed 's/^[[:space:]]*//;s/[[:space:]]*$//')
    [[ -z "$line" ]] && continue
    status=$(echo "$line" | python3 -c "import sys,json; print(json.load(sys.stdin)['status'])" 2>/dev/null || echo "unknown")
    total=$((total + 1))
    case "$status" in
        passed) passed=$((passed + 1)) ;;
        skipped) skipped=$((skipped + 1)) ;;
    esac
done < "$ARTIFACT_FILE"

if (( total == 0 )); then
    percentage="0.00%"
else
    percentage=$(python3 -c "print(f'{passed / total * 100:.2f}%')" 2>/dev/null || echo "0.00%")
fi

# 生成日期
date_str=$(date '+%Y-%m-%d')

# 构建替换文本
replacement="<!-- doc-numbers -->\n**${percentage}**（passed / 执行 ${total}；跳过 ${skipped}；${date_str} 基线，护栏预算：步数 10000 / 墙钟 5000ms / 内存 128MB）\n<!-- /doc-numbers -->"

# 使用 Python 替换标记之间的内容
python3 - "$ARTIFACT_FILE" "$README_FILE" "$percentage" "$total" "$skipped" "$date_str" <<'PYEOF'
import sys
import re

artifact_file = sys.argv[1]
readme_file = sys.argv[2]
percentage = sys.argv[3]
total = sys.argv[4]
skipped = sys.argv[5]
date_str = sys.argv[6]

replacement = (
    f"<!-- doc-numbers -->\n"
    f"**{percentage}**（passed / 执行 {total}；跳过 {skipped}；{date_str} 基线，护栏预算：步数 10000 / 墙钟 5000ms / 内存 128MB）\n"
    f"<!-- /doc-numbers -->"
)

with open(readme_file, "r", encoding="utf-8") as f:
    content = f.read()

pattern = r"<!-- doc-numbers -->.*?<!-- /doc-numbers -->"
new_content = re.sub(pattern, replacement, content, flags=re.DOTALL)

if new_content == content:
    # 没有找到标记，追加到文件末尾
    new_content = content.rstrip() + "\n\n" + replacement + "\n"

with open(readme_file, "w", encoding="utf-8") as f:
    f.write(new_content)

print(f"已更新 {readme_file}：{percentage}")
PYEOF