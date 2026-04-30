# LaTeX Compilation Fix — 2026-04-30

## Problem

LaTeX Workshop (VS Code) was failing with:
```
ERROR - Cannot find 'main.bcf'!
```

Two compounding root causes:

1. **Biber PAR cache corruption** — Biber is a packed Perl binary that extracts itself to a temp directory (`/tmp/par-raphaelvochtel/cache-.../`). That cache had become corrupted, causing a `Unicode::UCD: failed to find unicore/version` error mid-processing. Biber would crash silently after "Found BibTeX data source 'literature.bib'" and write an empty `main.bbl`.

2. **`autoClean.run: "onBuilt"` fires after each individual tool** — The clean list included `*.bcf`. Since cleaning runs after pdflatex (step 1), `main.bcf` was deleted before biber (step 2) could read it. This was a secondary problem that surfaced once the cache was fixed.

## Fix

1. **Cleared the biber cache:**
   ```bash
   rm -rf /private/var/folders/9p/tt6577814cv16gnvcskwn63r0000gn/T/par-7261706861656c766f636874656c/
   ```

2. **Changed biber args** in VS Code user settings from `%OUTDIR%/%DOCFILE%` (which produced `.//main` — a relative path biber couldn't resolve) to `%DOC%` (absolute path):
   ```json
   { "name": "biber", "args": ["%DOC%"] }
   ```

3. **Removed `*.bcf` and `*.run.xml` from `clean.fileTypes`** so the auto-cleaner doesn't delete intermediate biblatex files between build steps.
