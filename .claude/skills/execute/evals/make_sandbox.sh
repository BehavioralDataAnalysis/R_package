#!/usr/bin/env bash
# Make a throwaway clone of the repo's develop branch for one eval run.
#
#   make_sandbox.sh <dest-dir> [with_skill]
#
# The clone has no git remote, so nothing a run does can reach GitHub or the
# real checkout through git. With "with_skill", the current skill (without
# its evals/) is copied in and committed, as it would be once the skill is
# committed in the real repo, so the run starts from a clean tree.
set -euo pipefail

dest="$1"
mode="${2:-}"
repo="$(git -C "$(dirname "$0")" rev-parse --show-toplevel)"
skill="$repo/.claude/skills/execute"

rm -rf "$dest"
git clone -q --branch develop "$repo" "$dest"
git -C "$dest" remote remove origin

if [ "$mode" = "with_skill" ]; then
  mkdir -p "$dest/.claude/skills/execute"
  cp -r "$skill/SKILL.md" "$skill/references" "$skill/scripts" "$dest/.claude/skills/execute/"
  git -C "$dest" add .claude/skills/execute
  git -C "$dest" -c user.name="eval" -c user.email="eval@example.invalid" \
    commit -q -m "Add execute skill (eval sandbox)"
fi

echo "$dest: $(git -C "$dest" log --oneline -1)"
