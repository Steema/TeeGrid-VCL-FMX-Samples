param(
    [Parameter(Mandatory)][string]$GridSource,
    [string]$DelphiRoot = $env:BDS,
    [string]$ExtraPath = '',
    [string]$ResourcePath = '',
    [string]$BISamples,
    [switch]$Demos,
    [ValidateRange(1,3600)][int]$TimeoutSeconds = 30
)
$ErrorActionPreference = 'Stop'
$GridSource = (Resolve-Path $GridSource).Path
if (!$DelphiRoot) { throw 'Set BDS or specify -DelphiRoot' }
$DelphiRoot = (Resolve-Path $DelphiRoot).Path
if ($BISamples) { $BISamples = (Resolve-Path $BISamples).Path }
$compiler = @("$DelphiRoot/bin64/dcc32.exe","$DelphiRoot/bin/dcc32.exe") |
    Where-Object { Test-Path $_ } | Select-Object -First 1
if (!$compiler) { throw 'Delphi Win32 compiler not found' }
$lib = "$DelphiRoot/lib/win32/release"
$paths = "$GridSource;$GridSource/VCL;$GridSource/FMX;$lib"
if ($ExtraPath) { $paths += ";$ExtraPath" }
$output = Join-Path ([IO.Path]::GetTempPath()) ("TeeGrid-" + [guid]::NewGuid())
Write-Host "Build logs and binaries in $output"
$failures = @()
$cases = 0

function Invoke-GridCheck($project, $name, $defines) {
    $out = Join-Path $output $name
    New-Item $out -ItemType Directory | Out-Null
    $options = @('-B','-Q',"-E$out","-N0$out","-U$paths","-I$paths","-R$paths;$ResourcePath",
        '-NSSystem;Data;Win;Vcl;Winapi;Datasnap;System.Win;Vcl.Imaging;Vcl.Samples;VCLTee')
    if ($defines) { $options += "-D$defines" }
    Push-Location $project.DirectoryName
    try {
        & $compiler @options $project.Name *> "$out/build.log"
        if ($LASTEXITCODE) {
            Get-Content "$out/build.log" | Select-String "Error:|Fatal:| Error | Fatal " | Select-Object -First 5 | Out-Host
            throw 'Compilation failed'
        }
        $exe = Join-Path $out ($project.BaseName + '.exe')
        $cwd = $project.DirectoryName
        if ($name -eq 'TeeBI_Customer_Orders' -and $BISamples) { $cwd = $BISamples }
        if ($name -eq 'TeeGrid_Pictures') {
            Copy-Item "$PSScriptRoot/../docs/img/embarcadero_logo.png" $out
            Copy-Item "$PSScriptRoot/../demos/FireMonkey/TeeGridFeatures/Images/logo-steema-v2.png" "$out/steema_logo.png"
            $cwd = $out
        }
        $start = @{
            FilePath = $exe
            ArgumentList = '--autorun'
            PassThru = $true
            WindowStyle = 'Hidden'
            WorkingDirectory = $cwd
            RedirectStandardOutput = "$out/stdout.txt"
            RedirectStandardError = "$out/stderr.txt"
        }
        $process = Start-Process @start
        try {
            if (!$process.WaitForExit($TimeoutSeconds * 1000)) {
                $process.Kill()
                throw 'Timeout'
            }
            $process.WaitForExit()
            if ($process.ExitCode -eq 0 -and $defines -and
                !(Select-String -Path "$out/stdout.txt" -Pattern '^PASS$' -Quiet)) {
                throw 'Missing dataset test result'
            }
            if ($process.ExitCode -ne 0) {
                foreach ($log in "$exe.log","$out/stdout.txt","$out/stderr.txt") {
                    if (Test-Path $log) { Get-Content $log | Out-Host }
                }
                throw "Exit code $($process.ExitCode)"
            }
        } finally { $process.Dispose() }
    } finally { Pop-Location }
}

$tests = Get-Item "$PSScriptRoot/DataSetRowTests.dpr"
$jobs = foreach ($ui in 'VCL','FMX') {
    foreach ($db in 'ClientDataSet','FireDAC') {
        [pscustomobject]@{Project=$tests; Name="$ui-$db"; Defines="TEST_$ui;TEST_$db"}
    }
}
if ($Demos) {
    $demoFiles = Get-ChildItem "$PSScriptRoot/../demos/VCL","$PSScriptRoot/../demos/VirtualData" -Recurse -Filter *.dpr
    if (!$demoFiles) { throw 'No demos found' }
    foreach ($demo in $demoFiles) {
        $jobs += [pscustomobject]@{Project=$demo; Name=$demo.BaseName; Defines=''}
    }
}
foreach ($job in $jobs) {
    $cases++
    try {
        Invoke-GridCheck $job.Project $job.Name $job.Defines
        Write-Host "PASS $($job.Name)"
    } catch {
        Write-Host "FAIL $($job.Name) $_"
        $failures += $job.Name
    }
}
Write-Host "$cases programs, $($failures.Count) failures"
if ($failures.Count) { exit 1 }
