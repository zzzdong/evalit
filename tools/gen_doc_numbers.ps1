#!/usr/bin/env pwsh
# 从 artifact.jsonl 汇总通过率，写入 README.md `<!-- doc-numbers -->` 标记间
# 格式：**XX.XX%**（passed / 执行 total；跳过 skipped；DATE 基线，护栏预算）
#
# 用法：
#   pwsh tools/gen_doc_numbers.ps1 [artifact.jsonl] [README.md]
# 默认读取 artifact.jsonl，写入 README.md

param(
    [string]$ArtifactFile = "artifact.jsonl",
    [string]$ReadmeFile = "README.md"
)

if (-not (Test-Path $ArtifactFile)) {
    Write-Error "找不到 artifact 文件：$ArtifactFile"
    exit 1
}

$total = 0
$passed = 0
$skipped = 0

Get-Content $ArtifactFile | ForEach-Object {
    $line = $_.Trim()
    if ($line) {
        $record = ConvertFrom-Json $line
        $status = $record.status
        $total++
        if ($status -eq 'passed') { $passed++ }
        elseif ($status -eq 'skipped') { $skipped++ }
    }
}

if ($total -eq 0) {
    $percentage = "0.00%"
} else {
    $percentage = "{0:N2}%" -f ($passed / $total * 100)
}

$dateStr = Get-Date -Format "yyyy-MM-dd"

$replacement = @"
<!-- doc-numbers -->
**$percentage**（passed / 执行 $total；跳过 $skipped；$date_str 基线，护栏预算：步数 10000 / 墙钟 5000ms / 内存 128MB）
<!-- /doc-numbers -->
"@

$content = Get-Content $ReadmeFile -Raw
$pattern = '(?s)<!-- doc-numbers -->.*?<!-- /doc-numbers -->'

if ($content -match $pattern) {
    $newContent = $content -replace $pattern, $replacement
} else {
    $newContent = $content.rtrim() + "`n`n" + $replacement + "`n"
}

$newContent | Set-Content $ReadmeFile -Encoding UTF8
Write-Output "已更新 $ReadmeFile：$percentage"