#!/usr/bin/env pwsh
<#
.SYNOPSIS
    按测试组件运行 evalit 的测试套件。

.DESCRIPTION
    仓库把测试划分成若干「组件」，每个组件是一个独立的 Cargo 测试 target：

        smoke        冒烟测试      —— 改动后的第一道关卡，秒级
        feature      特性测试      —— 单个语言特性的语义
        system       系统测试      —— 编译器 → Module → VM → 宿主的全链路
        correctness  正确性测试    —— 编译产物不变量与确定性
        regression   回归测试      —— 寄存器分配 / 栈槽 / 调用约定 / 字节码快照
        performance  性能测试      —— 负载下的结果精确性与资源护栏

    本脚本按「先快后慢」的顺序依次运行这些组件，并在任一组件失败时立刻停下，
    避免在已经失败的基础上继续消耗时间。

    设置 EVALIT_ARTIFACT=1 时，脚本会把每个测试用例的通过/失败写入
    artifact.jsonl，供 tools/compare_artifacts.py 做基线比较。

.PARAMETER Component
    要运行的组件：smoke / feature / system / correctness / regression /
    performance / all（默认）/ lib（crate 内单元测试）。
    可以重复指定，或用逗号分隔。

.PARAMETER NoDefaultFeatures
    关闭默认 feature（async）后再跑，用于验证同步路径。

.PARAMETER IncludeIgnored
    连同 #[ignore] 标记的耗时预算用例一起运行（只对 performance 组件有意义）。

.PARAMETER List
    只列出组件及其对应的 cargo 命令，不实际运行。

.EXAMPLE
    ./tools/run-tests.ps1 -Component smoke
    只跑冒烟测试。

.EXAMPLE
    ./tools/run-tests.ps1
    按顺序跑全部组件。

.EXAMPLE
    ./tools/run-tests.ps1 -Component performance -IncludeIgnored
    连同耗时预算用例一起跑性能组件。

.EXAMPLE
    EVALIT_ARTIFACT=1 ./tools/run-tests.ps1 -Component all
    跑全部组件并生成 artifact.jsonl。
#>
[CmdletBinding()]
param(
    [Parameter(Position = 0)]
    [string[]]$Component = @('all'),

    [switch]$NoDefaultFeatures,

    [switch]$IncludeIgnored,

    [switch]$List
)

$ErrorActionPreference = 'Stop'
Set-StrictMode -Version Latest

# 组件定义：顺序即推荐执行顺序（先快后慢）。
# key 是 Cargo 测试 target 名，value 是展示名与说明。
$Components = [ordered]@{
    'smoke'       = @{ Title = '冒烟测试';   Desc = '核心功能面是否还在（秒级）' }
    'feature'     = @{ Title = '特性测试';   Desc = '单个语言特性的语义是否正确' }
    'system'      = @{ Title = '系统测试';   Desc = '编译器 → Module → VM → 宿主全链路' }
    'correctness' = @{ Title = '正确性测试'; Desc = '编译产物不变量与编译确定性' }
    'regression'  = @{ Title = '回归测试';   Desc = '寄存器分配 / 栈槽 / ABI / 字节码快照' }
    'performance' = @{ Title = '性能测试';   Desc = '负载下的结果精确性与资源护栏' }
}

# 组件选择展开：all / 逗号分隔 / 重复参数。
$selected = @()
foreach ($entry in $Component) {
    foreach ($name in ($entry -split ',')) {
        $name = $name.Trim()
        if ($name -eq '') { continue }
        if ($name -eq 'all') {
            $selected += @($Components.Keys)
        }
        elseif ($name -eq 'lib') {
            $selected += @('lib')
        }
        elseif ($Components.Contains($name)) {
            $selected += $name
        }
        else {
            Write-Error "未知组件 '$name'。可用组件：$($Components.Keys -join ', '), lib, all"
        }
    }
}
$selected = @($selected | Select-Object -Unique)

if ($List) {
    Write-Output '可用组件：'
    Write-Output ''
    foreach ($key in $Components.Keys) {
        $meta = $Components[$key]
        Write-Output ("  {0,-12} {1,-8} {2}" -f $key, $meta.Title, $meta.Desc)
        Write-Output ("  {0,-12} {1,-8} {2}" -f '', '', "cargo test --test $key")
    }
    Write-Output ("  {0,-12} {1,-8} {2}" -f 'lib', '单元测试', 'cargo test --lib')
    Write-Output ''
    Write-Output ("  {0,-12} {1,-8} {2}" -f 'all', '全部', '按上面的顺序依次运行')
    exit 0
}

# 仓库根目录 = 本脚本所在目录的上一级。
$repoRoot = Split-Path -Parent $PSScriptRoot
Push-Location $repoRoot

# 从 cargo test 的输出里解析逐用例结果，写成 artifact.jsonl。
#
# cargo 默认格式每条用例占一行：
#     test control_flow::test_if_statement ... ok
#     test control_flow::test_if_statement ... FAILED
#     test performance::guardrails::x ... ignored
#
# test_id 采用 `<组件>::<用例路径>`，与 tools/compare_artifacts.py 的期望一致。
function Write-ArtifactFromLog {
    param(
        [Parameter(Mandatory)] [string] $LogFile,
        [Parameter(Mandatory)] [string] $Component,
        [Parameter(Mandatory)] [string] $ArtifactFile
    )

    $statusMap = @{ 'ok' = 'passed'; 'FAILED' = 'failed'; 'ignored' = 'skipped' }
    $records = New-Object System.Collections.Generic.List[string]

    foreach ($line in [System.IO.File]::ReadLines($LogFile)) {
        if ($line -match '^\s*test\s+(.+?)\s+\.\.\.\s+(ok|FAILED|ignored)\s*$') {
            $testName = $Matches[1]
            $status = $statusMap[$Matches[2]]
            $testId = "$Component::$testName"
            $records.Add(('{{"test_id":"{0}","status":"{1}","error":""}}' -f $testId, $status))
        }
    }

    if ($records.Count -gt 0) {
        Add-Content -LiteralPath $ArtifactFile -Value $records -Encoding utf8
    }
}

try {
    $cargoArgs = @('test')
    if ($NoDefaultFeatures) {
        $cargoArgs += '--no-default-features'
    }

    $artifactPath = $null
    if ($env:EVALIT_ARTIFACT) {
        $artifactPath = if ($env:EVALIT_ARTIFACT_FILE) { $env:EVALIT_ARTIFACT_FILE } else { 'artifact.jsonl' }
        # 每轮从空文件开始，便于与基线逐行比较。
        # 用 WriteAllText 而不是 Set-Content，避免多出一个空行。
        [System.IO.File]::WriteAllText($artifactPath, '')
    }

    $failed = @()
    $startedAll = Get-Date

    foreach ($name in $selected) {
        if ($name -eq 'lib') {
            $title = '单元测试'
            $desc = 'crate 内可见的纯函数与模块内测试'
            $cmdArgs = $cargoArgs + @('--lib')
        }
        else {
            $meta = $Components[$name]
            $title = $meta.Title
            $desc = $meta.Desc
            $cmdArgs = $cargoArgs + @('--test', $name)
        }

        if ($IncludeIgnored -and $name -eq 'performance') {
            $cmdArgs += @('--', '--ignored')
        }

        Write-Host ''
        Write-Host "============================================================"
        Write-Host "  [$name] $title — $desc"
        Write-Host "  cargo $($cmdArgs -join ' ')"
        Write-Host "============================================================"

        $started = Get-Date
        # stdout 用来解析逐用例结果，stderr 只是编译告警，分开捕获。
        # 注意：cargo 的 stderr 在 PowerShell 里会变成错误记录，若此时
        # $ErrorActionPreference 是 Stop，整个脚本会被第一行告警打断。
        $logFile = [System.IO.Path]::GetTempFileName()
        $errFile = [System.IO.Path]::GetTempFileName()
        $savedPreference = $ErrorActionPreference
        $ErrorActionPreference = 'Continue'
        try {
            & cargo @cmdArgs 2> $errFile | Tee-Object -FilePath $logFile | ForEach-Object { Write-Host $_ }
            $code = $LASTEXITCODE
        }
        finally {
            $ErrorActionPreference = $savedPreference
        }
        $elapsed = (Get-Date) - $started

        if ($artifactPath) {
            Write-ArtifactFromLog -LogFile $logFile -Component $name -ArtifactFile $artifactPath
        }
        Remove-Item -LiteralPath $logFile, $errFile -Force -ErrorAction SilentlyContinue

        if ($code -ne 0) {
            Write-Host "  [$name] 失败（耗时 $($elapsed.ToString('mm\:ss')))" -ForegroundColor Red
            $failed += $name
            # 任一组件失败即停止，避免在坏基础上继续消耗时间。
            break
        }
        Write-Host "  [$name] 通过（耗时 $($elapsed.ToString('mm\:ss')))" -ForegroundColor Green
    }

    $total = (Get-Date) - $startedAll
    Write-Host ''
    Write-Host '============================================================'
    if ($failed.Count -eq 0) {
        Write-Host "全部组件通过，总耗时 $($total.ToString('mm\:ss'))。" -ForegroundColor Green
    }
    else {
        Write-Host "失败组件：$($failed -join ', ')（总耗时 $($total.ToString('mm\:ss')))" -ForegroundColor Red
    }
    if ($artifactPath) {
        Write-Host "产物已写入：$artifactPath"
    }
    Write-Host '============================================================'

    if ($failed.Count -gt 0) { exit 1 }
}
finally {
    Pop-Location
}
