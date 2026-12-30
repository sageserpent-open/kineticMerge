param(
  [Parameter(Mandatory = $true)][string]$AssembleDir,
  [Parameter(Mandatory = $true)][string]$Version,
  [Parameter(Mandatory = $true)][string]$Platform,
  [Parameter(Mandatory = $true)][string]$WorkDir
)

$ErrorActionPreference = "Stop"

function Invoke-CliChecked {
  param(
    [Parameter(Mandatory = $true)][string]$Executable,
    [string[]]$Arguments = @(),
    [int]$ExpectedExitCode = 0,
    [Parameter(Mandatory = $true)][string]$StderrFile
  )

  if (Test-Path $StderrFile) { Remove-Item -Force $StderrFile }
  $prevEap = $ErrorActionPreference
  $ErrorActionPreference = "Continue"
  try {
    & $Executable @Arguments 2>$StderrFile
    $exitCode = $LASTEXITCODE
  }
  finally {
    $ErrorActionPreference = $prevEap
  }

  $stderrContent = if (Test-Path $StderrFile) { Get-Content -Raw $StderrFile } else { "" }
  if ($stderrContent -match "sun\.misc\.Unsafe") {
    Write-Error "FAIL: Unexpected sun.misc.Unsafe warning on stderr:`n$stderrContent"
    exit 1
  }
  if ($exitCode -ne $ExpectedExitCode) {
    Write-Error "FAIL: '$Executable $($Arguments -join ' ')' exited with $exitCode (expected $ExpectedExitCode).`nStderr:`n$stderrContent"
    exit 1
  }
}

function Invoke-Git {
  param(
    [Parameter(Mandatory = $true)][string]$RepoDir,
    [Parameter(Mandatory = $true)][string[]]$Arguments
  )

  $prevEap = $ErrorActionPreference
  $ErrorActionPreference = "Continue"
  try {
    $output = & git -C $RepoDir @Arguments
    $exitCode = $LASTEXITCODE
  }
  finally {
    $ErrorActionPreference = $prevEap
  }
  if ($exitCode -ne 0) {
    Write-Error "FAIL: git -C $RepoDir $($Arguments -join ' ') exited with $exitCode"
    exit 1
  }
  return $output
}

if (Test-Path $WorkDir) { Remove-Item -Recurse -Force $WorkDir }
New-Item -ItemType Directory -Path $WorkDir | Out-Null

Expand-Archive -Path (Join-Path $AssembleDir "kinetic-merge\jlink\kinetic-merge-$Version-$Platform.zip") -DestinationPath $WorkDir
Expand-Archive -Path (Join-Path $AssembleDir "kinetic-merge-tool\jlink\kinetic-merge-tool-$Version-$Platform.zip") -DestinationPath $WorkDir

$gitBin = Join-Path $WorkDir "kinetic-merge-$Version-$Platform\bin\kinetic-merge.bat"
$toolBin = Join-Path $WorkDir "kinetic-merge-tool-$Version-$Platform\bin\kinetic-merge-tool.bat"
$stderrFile = Join-Path $WorkDir "stderr.log"

$env:JAVA_HOME = ""

Write-Host "  Running $Platform binaries (with JAVA_HOME unset)..."
Invoke-CliChecked -Executable $gitBin -Arguments @("--version") -ExpectedExitCode 0 -StderrFile $stderrFile
Invoke-CliChecked -Executable $toolBin -Arguments @("--version") -ExpectedExitCode 0 -StderrFile $stderrFile

# --- 1. kinetic-merge-tool 3-way directory merge ---
$mergeDir = Join-Path $WorkDir "merge-fixture"
foreach ($side in @("base", "left", "right")) {
  New-Item -ItemType Directory -Path (Join-Path $mergeDir $side) -Force | Out-Null
}
Set-Content -Path (Join-Path $mergeDir "base\sample.txt") -Value @("alpha", "beta", "gamma")
Set-Content -Path (Join-Path $mergeDir "left\sample.txt") -Value @("alpha-left", "beta", "gamma")
Set-Content -Path (Join-Path $mergeDir "right\sample.txt") -Value @("alpha", "beta", "gamma-right")

Invoke-CliChecked -Executable $toolBin -Arguments @(
  "--no-progress",
  (Join-Path $mergeDir "base"),
  (Join-Path $mergeDir "left"),
  (Join-Path $mergeDir "right")
) -ExpectedExitCode 0 -StderrFile $stderrFile

$merged = Get-Content -Raw (Join-Path $mergeDir "left\sample.txt")
if (($merged -notmatch "alpha-left") -or ($merged -notmatch "gamma-right")) {
  Write-Error "FAIL: Unexpected kinetic-merge-tool merged content:`n$merged"
  exit 1
}

# --- 2. kinetic-merge Git CLI clean merge with rename/code-motion under core.autocrlf = true ---
Write-Host "  Running kinetic-merge.bat clean Git merge (core.autocrlf = true)..."
$cleanRepo = Join-Path $WorkDir "git-clean-fixture"
New-Item -ItemType Directory -Path $cleanRepo | Out-Null
Invoke-Git -RepoDir $cleanRepo -Arguments @("-c", "init.defaultBranch=main", "init", "-q") | Out-Null
Invoke-Git -RepoDir $cleanRepo -Arguments @("config", "user.name", "Smoke Test") | Out-Null
Invoke-Git -RepoDir $cleanRepo -Arguments @("config", "user.email", "smoke@example.com") | Out-Null
Invoke-Git -RepoDir $cleanRepo -Arguments @("config", "core.autocrlf", "true") | Out-Null

New-Item -ItemType Directory -Path (Join-Path $cleanRepo "sub") -Force | Out-Null
Set-Content -Path (Join-Path $cleanRepo "sub\sample.txt") -Value @(
  "alpha one two",
  "beta three four",
  "gamma five six",
  "delta seven eight",
  "epsilon nine ten",
  "zeta eleven twelve"
)
Set-Content -Path (Join-Path $cleanRepo "helper.txt") -Value @(
  "function computeWidget alpha bravo charlie",
  "step delta echo foxtrot golf hotel",
  "return india juliet kilo lima mike"
)
Invoke-Git -RepoDir $cleanRepo -Arguments @("add", "sub/sample.txt", "helper.txt") | Out-Null
Invoke-Git -RepoDir $cleanRepo -Arguments @("commit", "-q", "-m", "Base commit") | Out-Null

Invoke-Git -RepoDir $cleanRepo -Arguments @("checkout", "-q", "-b", "feature") | Out-Null
Set-Content -Path (Join-Path $cleanRepo "sub\sample.txt") -Value @(
  "alpha one two",
  "beta three four",
  "gamma five six",
  "delta seven eight",
  "epsilon nine ten",
  "zeta-feature eleven twelve"
)
Invoke-Git -RepoDir $cleanRepo -Arguments @("mv", "helper.txt", "sub/helper-renamed.txt") | Out-Null
Invoke-Git -RepoDir $cleanRepo -Arguments @("add", "sub/sample.txt") | Out-Null
Invoke-Git -RepoDir $cleanRepo -Arguments @("commit", "-q", "-m", "Feature edits and rename") | Out-Null

Invoke-Git -RepoDir $cleanRepo -Arguments @("checkout", "-q", "main") | Out-Null
Set-Content -Path (Join-Path $cleanRepo "sub\sample.txt") -Value @(
  "alpha-main one two",
  "beta three four",
  "gamma five six",
  "delta seven eight",
  "epsilon nine ten",
  "zeta eleven twelve"
)
Set-Content -Path (Join-Path $cleanRepo "helper.txt") -Value @(
  "function computeWidget alpha bravo charlie",
  "step delta echo foxtrot golf hotel updated-on-main",
  "return india juliet kilo lima mike"
)
Invoke-Git -RepoDir $cleanRepo -Arguments @("add", "sub/sample.txt", "helper.txt") | Out-Null
Invoke-Git -RepoDir $cleanRepo -Arguments @("commit", "-q", "-m", "Main edits") | Out-Null

Push-Location $cleanRepo
try {
  Invoke-CliChecked -Executable $gitBin -Arguments @("--no-progress", "--no-diagram", "feature") -ExpectedExitCode 0 -StderrFile $stderrFile
}
finally {
  Pop-Location
}

$cleanStatus = (Invoke-Git -RepoDir $cleanRepo -Arguments @("status", "--porcelain")) -join "`n"
if (-not [string]::IsNullOrWhiteSpace($cleanStatus)) {
  Write-Error "FAIL: Expected clean git status after clean merge, got:`n$cleanStatus"
  exit 1
}

$sampleRaw = [System.IO.File]::ReadAllText((Join-Path $cleanRepo "sub\sample.txt"))
if (($sampleRaw -notmatch "alpha-main one two") -or ($sampleRaw -notmatch "zeta-feature eleven twelve") -or (-not $sampleRaw.Contains("`r`n"))) {
  Write-Error "FAIL: Unexpected sub\sample.txt after clean merge:`n$sampleRaw"
  exit 1
}

$renamedPath = Join-Path $cleanRepo "sub\helper-renamed.txt"
if ((Test-Path (Join-Path $cleanRepo "helper.txt")) -or (-not (Test-Path $renamedPath))) {
  Write-Error "FAIL: Expected helper.txt to be renamed to sub\helper-renamed.txt"
  exit 1
}

$renamedRaw = [System.IO.File]::ReadAllText($renamedPath)
if (($renamedRaw -notmatch "updated-on-main") -or (-not $renamedRaw.Contains("`r`n"))) {
  Write-Error "FAIL: Expected migrated edit and CRLF in sub\helper-renamed.txt, got:`n$renamedRaw"
  exit 1
}

# --- 3. kinetic-merge Git CLI conflicted merge under core.autocrlf = true ---
Write-Host "  Running kinetic-merge.bat conflicted Git merge (core.autocrlf = true)..."
$conflictRepo = Join-Path $WorkDir "git-conflict-fixture"
New-Item -ItemType Directory -Path $conflictRepo | Out-Null
Invoke-Git -RepoDir $conflictRepo -Arguments @("-c", "init.defaultBranch=main", "init", "-q") | Out-Null
Invoke-Git -RepoDir $conflictRepo -Arguments @("config", "user.name", "Smoke Test") | Out-Null
Invoke-Git -RepoDir $conflictRepo -Arguments @("config", "user.email", "smoke@example.com") | Out-Null
Invoke-Git -RepoDir $conflictRepo -Arguments @("config", "core.autocrlf", "true") | Out-Null

Set-Content -Path (Join-Path $conflictRepo "conflict.txt") -Value @(
  "header alpha bravo charlie",
  "context delta echo foxtrot",
  "target golf hotel india",
  "middle juliet kilo lima",
  "footer mike november oscar"
)
Invoke-Git -RepoDir $conflictRepo -Arguments @("add", "conflict.txt") | Out-Null
Invoke-Git -RepoDir $conflictRepo -Arguments @("commit", "-q", "-m", "Base conflict file") | Out-Null

Invoke-Git -RepoDir $conflictRepo -Arguments @("checkout", "-q", "-b", "other") | Out-Null
Set-Content -Path (Join-Path $conflictRepo "conflict.txt") -Value @(
  "header alpha bravo charlie",
  "context delta echo foxtrot",
  "otherchange papa quebec romeo",
  "middle juliet kilo lima",
  "footer mike november oscar"
)
Invoke-Git -RepoDir $conflictRepo -Arguments @("add", "conflict.txt") | Out-Null
Invoke-Git -RepoDir $conflictRepo -Arguments @("commit", "-q", "-m", "Other conflicting edit") | Out-Null

Invoke-Git -RepoDir $conflictRepo -Arguments @("checkout", "-q", "main") | Out-Null
Set-Content -Path (Join-Path $conflictRepo "conflict.txt") -Value @(
  "header alpha bravo charlie",
  "context delta echo foxtrot",
  "ourschange sierra tango uniform",
  "middle juliet kilo lima",
  "footer mike november oscar"
)
Invoke-Git -RepoDir $conflictRepo -Arguments @("add", "conflict.txt") | Out-Null
Invoke-Git -RepoDir $conflictRepo -Arguments @("commit", "-q", "-m", "Main conflicting edit") | Out-Null

Push-Location $conflictRepo
try {
  Invoke-CliChecked -Executable $gitBin -Arguments @("--no-progress", "--no-diagram", "other") -ExpectedExitCode 1 -StderrFile $stderrFile
}
finally {
  Pop-Location
}

$conflictRaw = [System.IO.File]::ReadAllText((Join-Path $conflictRepo "conflict.txt"))
$headerIdx = $conflictRaw.IndexOf("header alpha bravo charlie")
$startIdx = $conflictRaw.IndexOf("<<<<<<<")
$baseIdx = $conflictRaw.IndexOf("|||||||")
$sepIdx = $conflictRaw.IndexOf("=======")
$endIdx = $conflictRaw.IndexOf(">>>>>>>")
$footerIdx = $conflictRaw.IndexOf("footer mike november oscar")

if ((-not $conflictRaw.Contains("`r`n")) -or ($headerIdx -lt 0) -or ($startIdx -le $headerIdx) -or ($baseIdx -le $startIdx) -or ($sepIdx -le $baseIdx) -or ($endIdx -le $sepIdx) -or ($footerIdx -le $endIdx)) {
  Write-Error "FAIL: Expected CRLF and minimal diff3 conflict hunk in conflict.txt, got:`n$conflictRaw"
  exit 1
}

$leftoverTemps = @(Get-ChildItem -Path $conflictRepo -Force -Filter ".merge_file_*")
if ($leftoverTemps.Count -gt 0) {
  Write-Error "FAIL: Leftover temporary files found in repo root: $($leftoverTemps.Name -join ', ')"
  exit 1
}

$conflictStatus = (Invoke-Git -RepoDir $conflictRepo -Arguments @("status", "--porcelain")) -join "`n"
if ($conflictStatus -notmatch "UU conflict\.txt") {
  Write-Error "FAIL: Expected 'UU conflict.txt' in git status, got:`n$conflictStatus"
  exit 1
}

Invoke-Git -RepoDir $conflictRepo -Arguments @("merge", "--abort") | Out-Null

Write-Host "  OK: $Platform smoke test passed!"
