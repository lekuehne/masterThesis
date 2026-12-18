# ==============================================================
#  run_pipeline.ps1  –  launcher for the 3-step microfluidics pipeline
#  (Windows PowerShell port of run_pipeline.sh)
#
#  Usage:
#    .\run_pipeline.ps1 <step> [OPTIONS]
#
#  Steps:
#    align     1_align.ijm        interactive: reference-line alignment
#    bgsub     2_bg_subtract.ijm  automatic:   rolling-ball background subtraction
#    measure   3_measure_roi.ijm  interactive: ROI check + measurement -> CSV
#
#  Options (PowerShell parameters, short aliases in brackets):
#    -Fiji      [ -f ]  PATH  Fiji executable (default: auto-detect)
#    -Input     [ -i ]  DIR   Base folder, e.g. C:\data\012-t3   (required)
#    -Only              FILE  Only process files listed in FILE (relative paths,
#                            one per line), e.g. <input>\realign.txt
#    -Overwrite          [sw] Redo everything. Default: outputs that already exist
#                            are omitted, so an interrupted run simply resumes.
#    -MacroDir  [ -m ]  DIR   Folder with the .ijm files [default: next to script]
#
#    -RefImage  [ -R ]  FILE  (align)   image on which the reference line is drawn
#    -RefLine   [ -L ]  FILE  (align)   saved straight-line .roi -> no drawing
#
#    -BgRadius  [ -b ]  NUM   (bgsub)   rolling-ball radius [default: 7]
#    -Gui                [sw] (bgsub)  run with Fiji GUI instead of --headless
#
#    -Roi       [ -r ]  FILE  (measure) RoiSet.zip (required)
#    -Output    [ -o ]  FILE  (measure) output CSV [default: <input>\results.csv]
#
#  Examples:
#    .\run_pipeline.ps1 align   -Input C:\data\012-t3 -RefImage C:\data\012-t3\ref\1_ch00.tif
#    .\run_pipeline.ps1 bgsub    -Input C:\data\012-t3 -BgRadius 7
#    .\run_pipeline.ps1 measure -Input C:\data\012-t3 -Roi C:\data\RoiSet.zip
# ==============================================================

[CmdletBinding()]
param(
    [Parameter(Position = 0)]
    [ValidateSet("align", "bgsub", "measure")]
    [string]$Step,

    [Alias('f')] [string]$Fiji,
    [Alias('i')] [string]$Input,
    [Alias('m')] [string]$MacroDir,
    [Alias('R')] [string]$RefImage,
    [Alias('L')] [string]$RefLine,
    [Alias('b')] [int]$BgRadius = 7,
    [Alias('r')] [string]$Roi,
    [Alias('o')] [string]$Output,
    [string]$Only,
    [switch]$Overwrite,
    [switch]$Gui
)

$ErrorActionPreference = 'Stop'

function Err  { Write-Host "ERROR: $args" -ForegroundColor Red;  exit 1 }
function Info { Write-Host "[INFO] $args" -ForegroundColor Cyan }
function Ok   { Write-Host "[ OK ] $args" -ForegroundColor Green }

function Abs-File {
    param([string]$Path, [string]$Label)
    if (-not $Path)      { Err "$Label is required" }
    if (-not (Test-Path -LiteralPath $Path -PathType Leaf)) { Err "$Label not found: $Path" }
    (Get-Item -LiteralPath $Path).FullName
}

# ── Positional step from remaining args (./run_pipeline.ps1 align ...) ──
if (-not $Step -and $args.Count -ge 1) { $Step = $args[0] }
if (-not $Step) { Err "First argument must be one of: align, bgsub, measure" }
$STEP = $Step

# ── Resolve & normalise paths ───────────────────────────────
if (-not $Input) { Err "Input directory required (-Input)" }
if (-not (Test-Path -LiteralPath $Input -PathType Container)) { Err "Input directory not found: $Input" }
$INPUT_DIR = (Get-Item -LiteralPath $Input).FullName
$INPUT_DIR = $INPUT_DIR.TrimEnd('\', '/') + '/'        # macros expect forward slashes

if ($RefImage) { $REF_IMAGE = Abs-File $RefImage 'Reference image' }
if ($RefLine)  { $REF_LINE  = Abs-File $RefLine  'Reference line ROI' }
if ($Only)     {
    $ONLY_LIST = Abs-File $Only '--only file'
} else { $ONLY_LIST = '' }

if (-not $MacroDir) { $MacroDir = $PSScriptRoot }
if (-not $MacroDir) { $MacroDir = (Get-Item -LiteralPath $MyInvocation.MyCommand.Path).DirectoryName }
$MACRO_DIR = $MacroDir.TrimEnd('\', '/') + '/'

$OVERWRITE = [bool]$Overwrite

# ── Fiji executable ─────────────────────────────────────────
if ($Fiji) {
    $FIJI_BIN = Abs-File $Fiji 'Fiji executable'
} else {
    $candidates = @()
    foreach ($n in @('fiji', 'ImageJ', 'ImageJ-win64')) {
        $c = Get-Command $n -ErrorAction SilentlyContinue
        if ($c) { $candidates += $c.Source }
    }
    $candidates += @(
        'C:\Program Files\ImageJ-win64\ImageJ-win64.exe',
        'C:\Program Files\Fiji.app\ImageJ-win64.exe',
        "$env:ProgramFiles\Fiji.app\ImageJ-win64.exe",
        "$env:USERPROFILE\Fiji.app\ImageJ-win64.exe",
        "$env:LOCALAPPDATA\Fiji.app\ImageJ-win64.exe"
    )
    foreach ($c in $candidates) {
        if ($c -and (Test-Path -LiteralPath $c -PathType Leaf)) { $FIJI_BIN = (Get-Item -LiteralPath $c).FullName; break }
    }
    if (-not $FIJI_BIN) { Err "Fiji executable not found. Use -Fiji C:\path\to\ImageJ-win64.exe" }
}

# ── Per-step configuration ─────────────────────────────────
$FIJI_FLAGS = @('--console')
switch ($STEP) {
    'align' {
        $MACRO = $MACRO_DIR + '1_align.ijm'
        $SRC   = $INPUT_DIR
        $ARG_STR = "input_dir=$INPUT_DIR|ref_image=$REF_IMAGE|ref_line=$REF_LINE|only_list=$ONLY_LIST|overwrite=$OVERWRITE|quit=true"
    }
    'bgsub' {
        $MACRO = $MACRO_DIR + '2_bg_subtract.ijm'
        $SRC   = $INPUT_DIR + 'aligned/'
        $ARG_STR = "input_dir=$INPUT_DIR|bg_radius=$BgRadius|only_list=$ONLY_LIST|overwrite=$OVERWRITE|quit=true"
        if (-not $Gui) { $FIJI_FLAGS = @('--headless') }
    }
    'measure' {
        $MACRO = $MACRO_DIR + '3_measure_roi.ijm'
        $SRC   = $INPUT_DIR + 'bg_subtracted/'
        if (-not $Roi)     { Err "ROI set required for 'measure' (-Roi)" }
        $ROI_SET    = Abs-File $Roi 'ROI set'
        if (-not $Output) { $OUTPUT_CSV = $INPUT_DIR + 'results.csv' }
        else              { $OUTPUT_CSV = Abs-File $Output 'Output CSV' }
        $ARG_STR = "input_dir=$INPUT_DIR|roi_set=$ROI_SET|output_csv=$OUTPUT_CSV|only_list=$ONLY_LIST|overwrite=$OVERWRITE|quit=true"
    }
}

if (-not (Test-Path -LiteralPath $MACRO -PathType Leaf)) { Err "Macro not found: $MACRO" }
if (-not (Test-Path -LiteralPath $SRC   -PathType Container)) { Err "Source folder not found: $SRC (previous step run?)" }

# ── Count TIFFs (recursive, skip output folders) ─────────────
function Count-Tiffs {
    param([string]$Root)
    (Get-ChildItem -LiteralPath $Root -Recurse -File -Include *.tif, *.tiff |
        Where-Object { $_.FullName -notmatch '[\\/](aligned|bg_subtracted)[\\/]' }).Count
}
$N_TIFFS = Count-Tiffs $SRC

Write-Host ''
Write-Host "=== Microfluidics pipeline: $STEP ==="
Write-Host "  Fiji   : $FIJI_BIN"
Write-Host "  Input  : $INPUT_DIR"
Write-Host "  Macro  : $MACRO"
if ($ONLY_LIST) { Write-Host "  Only   : $ONLY_LIST" }
Info "Found $N_TIFFS TIFF file(s) below $SRC"
if ($N_TIFFS -eq 0) { Err 'No TIFF files found.' }
Write-Host ''

# ── Run Fiji macro ──────────────────────────────────────────
# NOTE: 'align' and 'measure' need a GUI. 'bgsub' runs headless by default.
# Fiji returns exit code 0 even when the macro fails, so also scan its output.
$LOG_FILE = [System.IO.Path]::GetTempFileName()
try {
    $argLine = ($FIJI_FLAGS -join ' ') + " -macro `"$MACRO`" `"$ARG_STR`""
    $proc = Start-Process -FilePath $FIJI_BIN -ArgumentList $argLine `
        -Wait -PassThru -NoNewWindow `
        -RedirectStandardOutput $LOG_FILE -RedirectStandardError "$LOG_FILE.err"
    Get-Content $LOG_FILE, "$LOG_FILE.err" | ForEach-Object { Write-Host $_ }
    $EXIT_CODE = $proc.ExitCode
}
catch {
    $EXIT_CODE = 1
    Write-Host $_
}
finally {
    if ($EXIT_CODE -eq 0 -and
        (Select-String -Path $LOG_FILE, "$LOG_FILE.err" -Pattern 'Macro Error|Exception in thread' -Quiet)) {
        $EXIT_CODE = 1
    }
    Remove-Item $LOG_FILE, "$LOG_FILE.err" -Force -ErrorAction SilentlyContinue
}

Write-Host ''
if ($EXIT_CODE -eq 0) { Ok "Step '$STEP' finished." }
else                  { Err "Fiji exited with code $EXIT_CODE." }
if ($STEP -eq 'measure') { Ok "Results: $OUTPUT_CSV" }
exit 0
