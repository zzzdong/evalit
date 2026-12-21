#!/usr/bin/env python3
"""
基线比较器：比较两个 artifact.jsonl 文件，输出状态互换、回退、提升列表。

输入格式（每行一个 JSON 对象）：
    {"test_id": "...", "status": "passed|failed|skipped", "error": "..."}

输出：
    - 状态互换列表：同一 test_id 在两个文件中状态不同
    - 回退列表：baseline 为 passed，current 为 failed/skipped，或测试被删除
    - 提升列表：baseline 为 failed/skipped，current 为 passed
    非零退出码表示有回退（删除基线中已通过的测试也算回退）。
"""

import json
import sys
from typing import Dict, List, Tuple


def load_artifacts(path: str) -> Dict[str, dict]:
    """加载 artifact.jsonl，返回 {test_id: record} 映射。"""
    artifacts: Dict[str, dict] = {}
    with open(path, "r", encoding="utf-8") as f:
        for line in f:
            line = line.strip()
            if not line:
                continue
            record = json.loads(line)
            test_id = record["test_id"]
            artifacts[test_id] = record
    return artifacts


def compare(baseline: Dict[str, dict], current: Dict[str, dict]) -> Tuple[List[dict], List[dict], List[dict]]:
    """
    比较 baseline 和 current。
    
    返回：
        switches: 状态发生变化的 test_id 列表
        regressions: baseline passed -> current failed/skipped
        improvements: baseline failed/skipped -> current passed
    """
    switches: List[dict] = []
    regressions: List[dict] = []
    improvements: List[dict] = []

    all_test_ids = set(baseline.keys()) | set(current.keys())

    for test_id in sorted(all_test_ids):
        b = baseline.get(test_id)
        c = current.get(test_id)

        if b is None and c is not None:
            # 新增测试，不视为回退或提升
            continue
        if b is not None and c is None:
            # 基线中已通过的测试被删除属于回归：不能靠删测试让 CI 变绿。
            if b["status"] == "passed":
                switches.append({
                    "test_id": test_id,
                    "baseline_status": b["status"],
                    "current_status": "missing",
                    "baseline_error": b.get("error", ""),
                    "current_error": "test removed from current artifact",
                })
                regressions.append({
                    "test_id": test_id,
                    "baseline_status": b["status"],
                    "current_status": "missing",
                    "baseline_error": b.get("error", ""),
                    "current_error": "test removed from current artifact",
                })
            continue

        b_status = b["status"]
        c_status = c["status"]

        if b_status != c_status:
            switches.append({
                "test_id": test_id,
                "baseline_status": b_status,
                "current_status": c_status,
                "baseline_error": b.get("error", ""),
                "current_error": c.get("error", ""),
            })

            if b_status == "passed" and c_status in ("failed", "skipped"):
                regressions.append({
                    "test_id": test_id,
                    "baseline_status": b_status,
                    "current_status": c_status,
                    "baseline_error": b.get("error", ""),
                    "current_error": c.get("error", ""),
                })
            if b_status in ("failed", "skipped") and c_status == "passed":
                improvements.append({
                    "test_id": test_id,
                    "baseline_status": b_status,
                    "current_status": c_status,
                    "baseline_error": b.get("error", ""),
                    "current_error": c.get("error", ""),
                })

    return switches, regressions, improvements


def main():
    if len(sys.argv) != 3:
        print(f"用法：{sys.argv[0]} baseline.jsonl current.jsonl", file=sys.stderr)
        sys.exit(2)

    baseline_path = sys.argv[1]
    current_path = sys.argv[2]

    baseline = load_artifacts(baseline_path)
    current = load_artifacts(current_path)

    switches, regressions, improvements = compare(baseline, current)

    has_regression = len(regressions) > 0

    if switches:
        print("=== 状态互换列表 ===")
        for s in switches:
            print(f"  {s['test_id']}: {s['baseline_status']} -> {s['current_status']}")
            if s["baseline_error"]:
                print(f"    baseline error: {s['baseline_error']}")
            if s["current_error"]:
                print(f"    current error: {s['current_error']}")

    if regressions:
        print("\n=== 回退列表（baseline passed -> current failed/skipped/missing）===")
        for r in regressions:
            print(f"  {r['test_id']}: {r['baseline_status']} -> {r['current_status']}")
            if r["current_error"]:
                print(f"    error: {r['current_error']}")

    if improvements:
        print("\n=== 提升列表（baseline failed/skipped -> current passed）===")
        for i in improvements:
            print(f"  {i['test_id']}: {i['baseline_status']} -> {i['current_status']}")

    if not switches:
        print("无状态互换。")

    if has_regression:
        print(f"\n发现 {len(regressions)} 个回退，退出码非零。", file=sys.stderr)
        sys.exit(1)
    else:
        print("\n无回退。")
        sys.exit(0)


if __name__ == "__main__":
    main()