# Publishing the public version

The working repo (this folder) is private and stays the only place where you work. The public repo `Het_Det_Infl_Att` is a separate git clone, outside this folder (`~/Documents/Het_Det_Infl_Att`). `publish_public.sh` copies the public part of the working repo into that clone. Nothing of the public version is kept in the working repo.

Everything that should be public is prepared inside the working repo and only copied by the script. Nothing is edited by hand in the clone. The script never touches `.git`. The public README is `public_README.md` in the project root, copied as `README.md`. A LICENSE would be handled the same way (a file `public_LICENSE` and one more line in the script).

`publish_public.sh`, `public_README.md` and this file are in the project root, which is not mirrored, so only the files listed below end up in the public repo.

---

## First time (empty clone of the GitHub repo exists)

The empty repo `Het_Det_Infl_Att` is at `~/Documents/Het_Det_Infl_Att` with `origin` set. Fill it with the script, then commit and push from a terminal of your own:

```sh
~/Documents/inflation_exp/publish_public.sh ~/Documents/Het_Det_Infl_Att
cd ~/Documents/Het_Det_Infl_Att
git add .
git ls-files                       # last look at what becomes public
git commit -m "Initial commit"
git push -u origin main
```

Check `git config user.email` first, because GitHub shows it on every public commit.

---

## Every later update

1. **In the working repo:** rerun the pipeline if code or data changed (`source("code/00_master.R")`), then **recompile `latex/main.pdf`**. The PDF is copied as it is, so it must match the tex files.
2. **Preview (optional):**
   ```sh
   ~/Documents/inflation_exp/publish_public.sh ~/Documents/Het_Det_Infl_Att --dry-run
   ```
   Lists what would be transferred and changes nothing.
3. **Sync:**
   ```sh
   ~/Documents/inflation_exp/publish_public.sh ~/Documents/Het_Det_Infl_Att
   ```
   Prints the clone's `git status` at the end.
4. **Review in the clone:**
   ```sh
   cd ~/Documents/Het_Det_Infl_Att
   git status
   git diff --stat
   ```
5. **Commit and push:**
   ```sh
   git add -A
   git commit -m "Update paper and results"
   git push
   ```

Run the script as often as you like. A second run with nothing changed transfers nothing.

---

## What the script copies

| Working repo | Public clone | How |
|---|---|---|
| `code/` | `code/` | mirrored, deletions included |
| `output/` | `output/` | mirrored, deletions included, `*.rds` excluded |
| `latex/contents/` | `latex/contents/` | mirrored, deletions included, `99_old_contents.tex` excluded |
| `latex/main.tex`, `settings.tex`, `literature.bib`, `main.pdf` | same | single files, added or updated, never deleted |
| `.gitignore` | `.gitignore` | single file |
| `public_README.md` | `README.md` | single file, the public README |

`.DS_Store` and `.Rhistory` are excluded everywhere.

**Never public** (not in the whitelist, so they cannot leak by accident): `CLAUDE.md`, `claude_logs/`, `.claude/`, `.vscode/`, `documentation/`, `input_data/`, `latex/notes_for_later/`, LaTeX build files (`main-blx.bib`, `main.run.xml`, `main.synctex.gz`), `publish_public.*`, the working `README.md` (the public one is `public_README.md`).

---

## Things you do by hand

- **README.** The public README is `public_README.md` in the project root. When the working `README.md` changes (new switches, new outputs), port the change over yourself. `diff README.md public_README.md` shows the differences. The expected ones are the removed lines for `CLAUDE.md`, `to_do.md`, `notes_for_later/`, `documentation/`, `claude_logs/`, and the repo name in the tree.
- **New files.** A new file inside `code/`, `output/` or `latex/contents/` is picked up automatically. A new file directly in `latex/` (for example a second `.tex` or `.bib`), or a new top-level folder, must be added to `publish_public.sh` (the `for f in ...` list, or a new `sync_dir` line). A missing file shows up in the compile check below.
- **Single files deleted in the working repo** (for example `latex/settings.tex`) stay in the clone, because only the three folders are mirrored with deletion. Remove them by hand with `git rm`.
- **Compile check (recommended after a sync that adds files):**
  ```sh
  cd ~/Documents/Het_Det_Infl_Att/latex
  latexmk -pdf -interaction=nonstopmode -outdir=latex_output main.tex
  ```
  `latex/latex_output/` is in `.gitignore`, so the build does not get committed.
- **Local path in the code.** `code/00_master.R` contains `setwd("/Users/raphaelvochtel/...")` and `literature.bib` has Zotero `file = {...}` fields with local paths. Both are copied unchanged. Change them in the working repo if you want them gone from the public version.
- **Dangling mentions.** A comment in `code/helper_functions/bin_specs.R` (line 1) and one in `latex/contents/09_appendix.tex` (line 143) point to `notes_for_later/` and `documentation/`, which are not public. Harmless, but you can reword them in the working repo.

---

## Safety notes

- The script refuses to run unless the target is a git repository other than the working repo itself.
- `--delete` is applied only inside `code/`, `output/` and `latex/contents/` of the target. Always check the target path, and use `--dry-run` if unsure.
- Whatever you push to a public repo stays in its history. If something private gets committed by mistake, deleting it in a later commit does not remove it. Check `git ls-files` and `git diff --stat` before each push.
- Do not set the public clone up as a second remote of the working repo, and never push the working repo to the public remote.
