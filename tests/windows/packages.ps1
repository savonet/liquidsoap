# Installs a package from git that needs one from a directory, and runs a script
# using it.
param([Parameter(Mandatory)][string]$Liquidsoap)

$work = Join-Path ([IO.Path]::GetTempPath()) "liq-packages-$PID"
New-Item -ItemType Directory "$work\nested\lib", "$work\outer", "$work\radio" | Out-Null
$url = $work.Replace("\", "/")

function Check($what) {
  if ($LASTEXITCODE -ne 0) { Write-Host "$what failed."; exit 1 }
}

Set-Content "$work\nested\main.liq" "%include `"lib/hello.liq`"`nhello"
Set-Content "$work\nested\lib\hello.liq" 'def hello() = print("hello from nested") end'
Set-Content "$work\outer\main.liq" "%package `"nested`"`nnested"
Set-Content "$work\outer\liq_pkg.json" "{`"packages`": {`"nested`": `"file:$url/nested`"}}"
Set-Location "$work\outer"
git init -q; Check "git init"
git add .; Check "git add"
git -c user.name=test -c user.email=test@example.org commit -q -m v1; Check "git commit"
git tag v1; Check "git tag"

Set-Location "$work\radio"
$env:LIQ_CACHE_USER_DIR = "$work\cache"
& $Liquidsoap --add-package outer "git:file:///$url/outer#tag=v1"; Check "--add-package"
Set-Content script.liq "%package `"outer`"`nouter()`noutput.dummy(blank())`nthread.run(delay=0.1, shutdown)"

function Run($what) {
  $output = & $Liquidsoap --no-cache @args script.liq 2>&1 | Out-String
  Write-Host $output
  if (-not $output.Contains("hello from nested")) { Write-Host "$what failed."; exit 1 }
}

Run "run"
& $Liquidsoap --clear-packages; Check "--clear-packages"
if (Get-ChildItem "$work\cache\packages" -Exclude .lock) { Write-Host "Packages are left."; exit 1 }
& $Liquidsoap --install-packages; Check "--install-packages"
Run "run again"
Write-Host "Packages work."
exit 0
