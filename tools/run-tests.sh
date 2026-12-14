#!/usr/bin/env bash
#
# 按测试组件运行 evalit 的测试套件（POSIX 版，与 tools/run-tests.ps1 等价）。
#
# 仓库把测试划分成若干「组件」，每个组件是一个独立的 Cargo 测试 target：
#
#   smoke        冒烟测试      —— 改动后的第一道关卡，秒级
#   feature      特性测试      —— 单个语言特性的语义
#   system       系统测试      —— 编译器 → Module → VM → 宿主的全链路
#   correctness  正确性测试    —— 编译产物不变量与确定性
#   regression   回归测试      —— 寄存器分配 / 栈槽 / 调用约定 / 字节码快照
#   performance  性能测试      —— 负载下的结果精确性与资源护栏
#
# 用法：
#   ./tools/run-tests.sh                    # 按顺序跑全部组件
#   ./tools/run-tests.sh smoke              # 只跑冒烟测试
#   ./tools/run-tests.sh smoke,feature      # 跑多个组件
#   ./tools/run-tests.sh --no-default-features
#   ./tools/run-tests.sh --include-ignored  # 连同 #[ignore] 用例一起跑
#   ./tools/run-tests.sh --list             # 只列出组件
#
set -uo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$REPO_ROOT" || exit 1

COMPONENTS=(smoke feature system correctness regression performance)

NO_DEFAULT_FEATURES=0
INCLUDE_IGNORED=0
LIST_ONLY=0
SELECTED=()

while [ $# -gt 0 ]; do
    case "$1" in
        --no-default-features) NO_DEFAULT_FEATURES=1 ;;
        --include-ignored)     INCLUDE_IGNORED=1 ;;
        --list)                LIST_ONLY=1 ;;
        -h|--help)             sed -n '2,25p' "$0"; exit 0 ;;
        *)
            IFS=',' read -ra parts <<< "$1"
            for p in "${parts[@]}"; do
                p="${p// /}"
                [ -z "$p" ] && continue
                if [ "$p" = "all" ]; then
                    SELECTED+=("${COMPONENTS[@]}")
                elif [ "$p" = "lib" ]; then
                    SELECTED+=("lib")
                else
                    found=0
                    for c in "${COMPONENTS[@]}"; do
                        [ "$c" = "$p" ] && found=1 && break
                    done
                    if [ "$found" -eq 0 ]; then
                        echo "未知组件 '$p'。可用组件：${COMPONENTS[*]}, lib, all" >&2
                        exit 2
                    fi
                    SELECTED+=("$p")
                fi
            done
            ;;
    esac
    shift
done

if [ "$LIST_ONLY" -eq 1 ]; then
    echo "可用组件："
    echo
    for c in "${COMPONENTS[@]}"; do
        printf '  %-12s cargo test --test %s\n' "$c" "$c"
    done
    printf '  %-12s cargo test --lib\n' "lib"
    exit 0
fi

if [ ${#SELECTED[@]} -eq 0 ]; then
    SELECTED=("${COMPONENTS[@]}")
fi

CARGO_ARGS=(test)
if [ "$NO_DEFAULT_FEATURES" -eq 1 ]; then
    CARGO_ARGS+=(--no-default-features)
fi

if [ -n "${EVALIT_ARTIFACT:-}" ]; then
    ARTIFACT_FILE="${EVALIT_ARTIFACT_FILE:-artifact.jsonl}"
    : > "$ARTIFACT_FILE"
fi

FAILED=()
for name in "${SELECTED[@]}"; do
    if [ "$name" = "lib" ]; then
        TITLE="单元测试"
        ARGS=("${CARGO_ARGS[@]}" --lib)
    else
        TITLE="组件 $name"
        ARGS=("${CARGO_ARGS[@]}" --test "$name")
        if [ "$INCLUDE_IGNORED" -eq 1 ] && [ "$name" = "performance" ]; then
            ARGS+=(-- --ignored)
        fi
    fi

    echo
    echo "============================================================"
    echo "  [$name] $TITLE"
    echo "  cargo ${ARGS[*]}"
    echo "============================================================"

    LOG_FILE="$(mktemp)"
    cargo "${ARGS[@]}" 2>&1 | tee "$LOG_FILE"
    CODE=${PIPESTATUS[0]}

    # 从 cargo test 的输出里解析逐用例结果，写成 artifact.jsonl。
    # cargo 默认格式每条用例占一行：
    #     test control_flow::test_if_statement ... ok
    # test_id 采用 `<组件>::<用例路径>`，与 tools/compare_artifacts.py 的期望一致。
    if [ -n "${EVALIT_ARTIFACT:-}" ]; then
        while IFS= read -r line; do
            case "$line" in
                *" ... ok")      status=passed;  test_name="${line#test }"; test_name="${test_name%% ... ok}" ;;
                *" ... FAILED")  status=failed;  test_name="${line#test }"; test_name="${test_name%% ... FAILED}" ;;
                *" ... ignored") status=skipped; test_name="${line#test }"; test_name="${test_name%% ... ignored}" ;;
                *) continue ;;
            esac
            printf '{"test_id":"%s::%s","status":"%s","error":""}\n' "$name" "$test_name" "$status" >> "$ARTIFACT_FILE"
        done < <(grep -E '^test .* \.\.\. (ok|FAILED|ignored)$' "$LOG_FILE" || true)
    fi
    rm -f "$LOG_FILE"

    if [ "$CODE" -ne 0 ]; then
        echo "  [$name] 失败" >&2
        FAILED+=("$name")
        break
    fi
    echo "  [$name] 通过"
done

echo
if [ ${#FAILED[@]} -eq 0 ]; then
    echo "全部组件通过。"
    exit 0
fi
echo "失败组件：${FAILED[*]}" >&2
exit 1
