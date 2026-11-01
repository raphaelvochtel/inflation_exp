#!/bin/bash
# Mirror the public part of the working repo into a local clone of the public repo.
#
# Usage:  ./publish_public.sh /path/to/public/clone [--dry-run]
#
# What is public is decided here (whitelist). Everything is prepared inside the
# working repo and only copied; nothing is edited in the clone. The public README
# is public_README.md (copied as README.md). See publish_public.md.
set -euo pipefail

SRC="$(cd "$(dirname "$0")" && pwd)"
TARGET_ARG="${1:-}"
[ -n "$TARGET_ARG" ] || { echo "usage: ./publish_public.sh /path/to/public/clone [--dry-run]"; exit 1; }
[ -d "$TARGET_ARG/.git" ] || { echo "error: $TARGET_ARG is not a git repository"; exit 1; }
TARGET="$(cd "$TARGET_ARG" && pwd)"
[ "$TARGET" != "$SRC" ] || { echo "error: target is the working repo itself"; exit 1; }

DRY=""
if [ "${2:-}" = "--dry-run" ]; then DRY="--dry-run"; fi

# folders that are mirrored 1:1 (files removed in the working repo are removed in the clone)
sync_dir() {  # sync_dir <relative dir> [extra rsync args]
  local d="$1"; shift
  rsync -a -v --delete $DRY --exclude='.DS_Store' --exclude='.Rhistory' "$@" "$SRC/$d/" "$TARGET/$d/"
}

mkdir -p "$TARGET/latex"
sync_dir code
sync_dir output --exclude='*.rds'
sync_dir latex/contents --exclude='99_old_contents.tex'

# single files (added, never deleted)
for f in main.tex settings.tex literature.bib main.pdf; do
  rsync -a $DRY "$SRC/latex/$f" "$TARGET/latex/$f"
done
rsync -a $DRY "$SRC/.gitignore" "$TARGET/.gitignore"
rsync -a -v $DRY "$SRC/public_README.md" "$TARGET/README.md"

echo
echo "Target: $TARGET ($(git -C "$TARGET" remote get-url origin 2>/dev/null || echo 'no remote yet'))"
if [ -n "$DRY" ]; then echo "(dry run: nothing was changed)"; else git -C "$TARGET" status --short; fi
