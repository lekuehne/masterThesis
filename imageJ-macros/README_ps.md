# Windows PowerShell Quickstart for the Microfluidics Pipeline

## What is PowerShell?
PowerShell is a command‑line shell and scripting language built into Windows. It lets you run programs (like Fiji) and pass parameters easily. Scripts here have a `.ps1` extension.

### Running a script (first time only)
```powershell
# Allow scripts to run in this session (not permanent)
Set-ExecutionPolicy -Scope Process -ExecutionPolicy Bypass

# Then run normally
.\run_pipeline.ps1 align -Input ..\data
```

Or bypass inline (no permanent change):
```powershell
pwsh -ExecutionPolicy Bypass -File run_pipeline.ps1 align -Input ..\data
```

---

## Pipeline Steps

### 1. `align` – Reference‑line alignment
- Finds a structural edge in your images and rotates/translates every TIFF so that edge is parallel to a saved reference line.
- **First run**: you draw the reference line on one channel; it is saved as `aligned/reference_line.roi`.
- **Later runs**: the script re‑uses the saved line (skip drawing with `-RefLine`).
- **GUI needed**: yes – the macro opens image windows for you to draw the line.
- **Typical command**:
  ```powershell
  .\run_pipeline.ps1 align -Input ..\012-t3 -RefImage ..\012-t3\anyname\7_ch00.tif
  ```

### 2. `bgsub` – Rolling‑ball background subtraction
- Runs fully automated (headless) on all TIFFs in the `aligned/` folder.
- Subtracts a rolling‑ball background of a user‑specified radius (default 7 px).
- **Output**: `bg_subtracted/` folder with processed TIFFs.
- **GUI optional**: add `-Gui` to run with the Fiji interface instead of headless.
- **Typical command**:
  ```powershell
  .\run_pipeline.ps1 bgsub -Input ..\012-t3 -BgRadius 7
  # or with GUI:
  .\run_pipeline.ps1 bgsub -Input ..\012-t3 -BgRadius 7 -Gui
  ```

### 3. `measure` – ROI measurement → CSV
- Opens each background‑subtracted image together with a ROI set (`RoiSet.zip`).
- You can move ROIs, choose **Measure**, **Skip**, **Flag for re‑alignment**, or **Abort**.
- Results are appended to `results.csv` (or a file you specify with `-Output`).
- **GUI needed**: yes – you interact with image windows and press hotkeys (F2 / F1 to step through ROIs).
- **Typical command**:
  ```powershell
  .\run_pipeline.ps1 measure -Input ..\012-t3 -Roi ..\RoiSet.zip
  ```

---

## Common Options (short aliases in brackets)

| Option | Short | Description |
|---|---|---|
| `-Fiji` / `-f` | Path to Fiji executable. Auto‑detects common install locations. |
| `-Input` / `-i` | Base folder containing your TIFFs (required). |
| `-Only` | Process only files listed in a text file (one relative path per line). |
| `-Overwrite` / `-sw` | Redo everything, ignoring existing outputs. |
| `-MacroDir` / `-m` | Folder with the `.ijm` macros [default: folder containing this script]. |
| `-RefImage` / `-R` | (align) Reference image for step 1. |
| `-RefLine` / `-L` | (align) Pre‑saved `.roi` line; skip drawing. |
| `-BgRadius` / `-b` | (bgsub) Rolling‑ball radius in pixels [default 7]. |
| `-Gui` | (bgsub) Run with Fiji GUI instead of headless. |
| `-Roi` / `-r` | (measure) Path to `RoiSet.zip` (required). |
| `-Output` / `-o` | (measure) Output CSV path [default: `<input>/results.csv`]. |

---

## Data Layout and File Naming

The input folder (`--input`) is the base directory. All TIFF files below it (at any depth) are processed recursively. The script creates `aligned/` and `bg_subtracted/` sub‑folders that mirror the relative path of each raw TIFF file, so the output hierarchy mirrors the input hierarchy.

```
012-t3/                      ← --input  (012 = experiment, t3 = time point)
├── anyname/                 ← raw TIFFs: free naming, any depth
│   ├── 7_ch00.tif
│   └── 7_ch01.tif
├── aligned/anyname/         ← step 1 output (mirrors input tree)
│   ├── 7_ch00.tif
│   └── reference_line.roi
├── bg_subtracted/anyname/   ← step 2 output (mirrors input tree)
│   └── 7_ch00.tif
├── results.csv              ← step 3 output
└── realign.txt              ← files flagged in step 3 (optional)
```

File names must follow the convention:
`<experiment>-t<timepoint>_TileScan<no>_<chip>_ch<channel>.tif`
- `<experiment>` – e.g., `012`
- `t<timepoint>` – e.g., `t1`
- `TileScan<no>` – e.g., `TileScan 6` or `TileScan6`
- `<chip>` – any text without an underscore (e.g., `19`, `B`, `PB`)
- `ch<channel>` – e.g., `ch01`

Example file name: `012-t1_TileScan 6_19_ch01.tif` → Experiment=012, Timepoint=1, TileScan=6, Chip=19, Channel=01.

Folder names are free and can be any depth; only the file names are parsed for metadata. Channel sets are files that differ only by the `_chXX` suffix (e.g., `7_ch00.tif` and `7_ch01.tif` belong to the same set).

All TIFF files below `--input` are found recursively; files located inside `aligned/` or `bg_subtracted/` are ignored when scanning the raw data.

---

## Resuming Interrupted Runs

By default, work already done is omitted, so an aborted or crashed run can simply be re‑run with the same command:

- **align**: a channel set is omitted if all its files already exist in `aligned/`. An existing `aligned/reference_line.roi` is re‑used.
- **bgsub**: files already in `bg_subtracted/` are omitted.
- **measure**: the CSV is saved after every set. On restart the existing CSV is loaded and sets already in it are omitted. Sets you skipped or flagged are asked again.

Use `-Overwrite` to restart from scratch (draws a new reference line).

---

## Windows‑specific Notes

- Paths: use backslashes `\` or forward slashes `/` – both work.
- The `.ijm` macros run unmodified on Windows (ImageJ/Fiji native).
- Steps `align` and `measure` need a GUI; they work natively on Windows – no X11 or VNC required.
- If Fiji is not in a standard location, pass its full path with `-Fiji C:\path\to\ImageJ-win64.exe`.