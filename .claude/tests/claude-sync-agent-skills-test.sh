#!/usr/bin/env bash
set -Eeuo pipefail

script_dir="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"
repo_root="$(cd -- "$script_dir/../.." && pwd)"
sync_bin="$repo_root/bin/claude-sync-agent-skills"

tmp="$(mktemp -d)"
trap 'rm -rf -- "$tmp"' EXIT

pass=0
fail=0

assert_eq() {
  local label="$1" got="$2" want="$3"
  if [[ "$got" == "$want" ]]; then
    pass=$((pass + 1))
  else
    printf 'FAIL: %s: got %q, want %q\n' "$label" "$got" "$want" >&2
    fail=$((fail + 1))
  fi
}

assert_true() {
  local label="$1"
  shift
  if "$@"; then
    pass=$((pass + 1))
  else
    printf 'FAIL: %s (condition failed)\n' "$label" >&2
    fail=$((fail + 1))
  fi
}

assert_false() {
  local label="$1"
  shift
  if "$@"; then
    printf 'FAIL: %s (expected false)\n' "$label" >&2
    fail=$((fail + 1))
  else
    pass=$((pass + 1))
  fi
}

mkskill() {
  local dir="$1" name="$2"
  mkdir -p "$dir/$name"
  printf -- '---\nname: %s\ndescription: test\n---\n' "$name" >"$dir/$name/SKILL.md"
}

# Build a realistic fake home layout
fake_home="$tmp/home"
src="$fake_home/.agents/skills"
dst="$fake_home/.claude/skills"
ext="$tmp/external-skills"
mkdir -p "$src" "$dst" "$ext"

# 1. Source skills:
#    - real-skill: standard directory skill
#    - prelinked-rel: already linked via relative ../../.agents/skills/prelinked-rel
#    - legacy-migrated: currently exists in dst with .synced-from-codex marker
#    - conflict-unmanaged: exists in dst as a real dir without marker
#    - conflict-extlink: exists in dst as a symlink to a different location
#    - ext-linked: symlink in src pointing to external skill dir (not in dst yet)
#    - shared-ext: symlink in BOTH src and dst pointing to same external skill dir
#    - broken-link: broken symlink in src (must be ignored)
#    - empty-dir: directory with no SKILL.md (must be ignored)
#    - synced: reserved name in src (must be skipped, preserving dst/synced)
mkskill "$src" "real-skill"
mkskill "$src" "prelinked-rel"
mkskill "$src" "legacy-migrated"
mkskill "$src" "conflict-unmanaged"
mkskill "$src" "conflict-extlink"
mkskill "$src" "synced"
mkdir -p "$src/empty-dir"
mkskill "$ext" "ext-linked"
mkskill "$ext" "shared-ext"
mkskill "$ext" "other-ext"
ln -s "$ext/ext-linked" "$src/ext-linked"
ln -s "$ext/shared-ext" "$src/shared-ext"
ln -s "$ext/does-not-exist" "$src/broken-link"

# Pre-populate dst
ln -s "../../.agents/skills/prelinked-rel" "$dst/prelinked-rel"
ln -s "$ext/shared-ext" "$dst/shared-ext"
ln -s "$ext/other-ext" "$dst/conflict-extlink"
ln -s "$ext/other-ext" "$dst/external-only"

mkskill "$dst" "legacy-migrated"
printf 'source=old\n' >"$dst/legacy-migrated/.synced-from-codex"

mkskill "$dst" "legacy-stale"
printf 'source=old\n' >"$dst/legacy-stale/.synced-from-codex"

mkskill "$dst" "conflict-unmanaged"
printf 'custom-content\n' >"$dst/conflict-unmanaged/local.txt"

mkskill "$dst" "claude-only"
mkdir -p "$dst/synced/bucket"
printf 'keep-me\n' >"$dst/synced/bucket/data.txt"

# Stale managed symlinks (both absolute and relative)
ln -s "$src/removed-abs" "$dst/removed-abs"
ln -s "../../.agents/skills/removed-rel" "$dst/removed-rel"

# Test 1: --dry-run makes zero mutations
dry_out="$("$sync_bin" --dry-run --source "$src" --dest "$dst")"
assert_true "dry-run reports summary" grep -q "done: linked=2 migrated=1 unchanged=2 skipped=3 pruned=3 (dry run)" <<<"$dry_out"
assert_false "dry-run did not create real-skill" test -e "$dst/real-skill"
assert_true "dry-run kept legacy-migrated as real dir" test -d "$dst/legacy-migrated"
assert_false "dry-run did not convert legacy-migrated to symlink" test -L "$dst/legacy-migrated"
assert_true "dry-run kept removed-abs symlink" test -L "$dst/removed-abs"
assert_true "dry-run kept legacy-stale dir" test -d "$dst/legacy-stale"

# Test 2: real run
run_out="$("$sync_bin" --source "$src" --dest "$dst")"
assert_true "real run reports summary" grep -q "done: linked=2 migrated=1 unchanged=2 skipped=3 pruned=3$" <<<"$run_out"

# Linked new skills
assert_true "real-skill is symlink" test -L "$dst/real-skill"
assert_eq "real-skill target" "$(readlink -- "$dst/real-skill")" "$(realpath -- "$src")/real-skill"
assert_true "ext-linked is symlink" test -L "$dst/ext-linked"
assert_true "ext-linked SKILL.md readable through chain" test -s "$dst/ext-linked/SKILL.md"

# Migrated legacy copy
assert_true "legacy-migrated converted to symlink" test -L "$dst/legacy-migrated"
assert_eq "legacy-migrated target" "$(readlink -- "$dst/legacy-migrated")" "$(realpath -- "$src")/legacy-migrated"

# Unchanged existing symlinks (not churned)
assert_eq "prelinked-rel stayed relative" "$(readlink -- "$dst/prelinked-rel")" "../../.agents/skills/prelinked-rel"
assert_eq "shared-ext stayed external" "$(readlink -- "$dst/shared-ext")" "$ext/shared-ext"

# Preserved non-managed entries
assert_false "conflict-unmanaged not replaced with symlink" test -L "$dst/conflict-unmanaged"
assert_true "conflict-unmanaged local file intact" test -f "$dst/conflict-unmanaged/local.txt"
assert_eq "conflict-extlink untouched" "$(readlink -- "$dst/conflict-extlink")" "$ext/other-ext"
assert_eq "external-only untouched" "$(readlink -- "$dst/external-only")" "$ext/other-ext"
assert_true "claude-only untouched" test -s "$dst/claude-only/SKILL.md"
assert_false "synced not replaced with symlink" test -L "$dst/synced"
assert_true "synced bucket data intact" test -f "$dst/synced/bucket/data.txt"

# Ignored invalid source entries
assert_false "broken-link not linked" test -L "$dst/broken-link"
assert_false "empty-dir not linked" test -e "$dst/empty-dir"

# Pruned stale managed entries
assert_false "removed-abs pruned" test -L "$dst/removed-abs"
assert_false "removed-rel pruned" test -L "$dst/removed-rel"
assert_false "legacy-stale pruned" test -e "$dst/legacy-stale"

# Test 3: idempotent second run
run2_out="$("$sync_bin" --source "$src" --dest "$dst")"
assert_true "second run is idempotent" grep -q "done: linked=0 migrated=0 unchanged=5 skipped=3 pruned=0$" <<<"$run2_out"

# Test 4: removing a skill from src prunes its link on next run
rm -rf -- "$src/real-skill"
run3_out="$("$sync_bin" --source "$src" --dest "$dst")"
assert_true "removed skill is pruned" grep -q "done: linked=0 migrated=0 unchanged=4 skipped=3 pruned=1$" <<<"$run3_out"
assert_false "real-skill symlink gone" test -L "$dst/real-skill"

# Test 5: refuses identical source and destination
if "$sync_bin" --source "$src" --dest "$src" >/dev/null 2>&1; then
  printf 'FAIL: identical source/dest should fail\n' >&2
  fail=$((fail + 1))
else
  pass=$((pass + 1))
fi

# Test 6: creates missing destination directory on real run (and not on dry-run)
fresh_dst="$tmp/fresh/skills"
"$sync_bin" --dry-run --source "$src" --dest "$fresh_dst" >/dev/null
assert_false "dry-run did not create missing dest" test -d "$fresh_dst"
"$sync_bin" --source "$src" --dest "$fresh_dst" >/dev/null
assert_true "real run created missing dest" test -d "$fresh_dst"
assert_true "real run linked into fresh dest" test -L "$fresh_dst/prelinked-rel"

printf 'claude-sync-agent-skills-test: %d passed, %d failed\n' "$pass" "$fail"
((fail == 0))
