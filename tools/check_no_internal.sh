#!/usr/bin/env bash
# check_no_internal.sh: refuse a commit that would add internal or Claude files,
# claude.ai links, "Claude-Session:" lines, secrets or names from
# tools/internal_names.txt (ignored, never committed). Run by the pre-commit
# hook (tools/githooks/pre-commit); install with: git config core.hooksPath tools/githooks
# Prints the file (and the added line's number) only, never the matched text.
set -u
root="$(git rev-parse --show-toplevel)" || exit 2
cd "$root" || exit 2
fail=0
refuse() { echo "check_no_internal: refused: $1" >&2; fail=1; }

# 1. paths that never belong in the repository
path_re='(^|/)CLAUDE\.md$|(^|/)\.claude/|(^|/)AGENTS\.md$|(^|/)\.cursor|(^|/)PLAN\.md$|prompt[^/]*\.md$|\.Rhistory$|(^|/)\.env($|\.)|^docs/(prompts|archive|releases|sessions)/|^docs/(decisions|release-process)\.md$|^docs/dataroom-|^docs/scope-[^/]*\.md$|^tools/mockups/|^tools/internal_names\.txt$|^announce/'
while IFS= read -r path; do
  [ -z "$path" ] && continue
  case "$path" in *.env.example) continue ;; esac
  if printf '%s\n' "$path" | grep -Eq "$path_re"; then refuse "internal path: $path"; fi
done < <(git diff --cached --name-only --diff-filter=ACMR)

# 2. added lines: links, trailers, secrets, internal names (the guard's own files are skipped)
link_re='claude\.ai/|/artifact/[0-9a-f-]{8,}|/code/session'
secret_re='AKIA[0-9A-Z]{16}|ghp_[A-Za-z0-9]{36}|github_pat_[A-Za-z0-9_]{20,}|sk-ant-[A-Za-z0-9_-]{10,}|sk-[A-Za-z0-9]{32,}|xox[baprs]-[A-Za-z0-9-]{10,}|-----BEGIN [A-Z ]*PRIVATE KEY-----|postgres(ql)?://[^:/@[:space:]]+:[^@[:space:]]+@|[Pp][Aa][Ss][Ss][Ww][Oo][Rr][Dd][[:space:]]*[=:][[:space:]]*["'"'"'][^"'"'"'<${[:space:]][^"'"'"'[:space:]]{7,}["'"'"']'
names_file="tools/internal_names.txt"
env_files=".env shiny_app/program/config/.env"
check_line() {  # $1 file, $2 line number, $3 text
  local file="$1" n="$2" text="$3"
  printf '%s' "$text" | grep -Eq "$link_re" && refuse "claude.ai link in $file:$n"
  printf '%s' "$text" | grep -Eiq '^[[:space:]]*Claude-Session:' && refuse "Claude-Session line in $file:$n"
  printf '%s' "$text" | grep -Eq "$secret_re" && refuse "secret pattern in $file:$n"
  if [ -f "$names_file" ]; then
    while IFS= read -r name; do
      case "$name" in ''|'#'*) continue ;; esac
      printf '%s' "$text" | grep -Fqi -- "$name" && refuse "internal name in $file:$n"
    done < "$names_file"
  fi
  for env_file in $env_files; do [ -f "$env_file" ] || continue  # a real value from a local .env (placeholders "<…>" skipped)
    while IFS='=' read -r key value; do
      case "$key" in ''|'#'*) continue ;; esac
      value="${value%\"}"; value="${value#\"}"
      case "$value" in ''|'<'*) continue ;; esac
      [ "${#value}" -ge 6 ] && printf '%s' "$text" | grep -Fq -- "$value" && refuse "a value from .env in $file:$n"
    done < "$env_file"
  done
}
file=""; n=0
while IFS= read -r line; do
  case "$line" in
    '+++ b/'*) file="${line#+++ b/}" ;;
    '@@ '*) n="$(printf '%s' "$line" | sed -E 's/^@@ -[0-9,]+ \+([0-9]+).*/\1/')"; n=$((n - 1)) ;;
    '+'*)
      n=$((n + 1))
      case "$file" in tools/check_no_internal.sh|tools/githooks/*) continue ;; esac
      check_line "$file" "$n" "${line#+}" ;;
    ' '*) n=$((n + 1)) ;;
  esac
done < <(git diff --cached --no-color --unified=0 --diff-filter=ACMR)

if [ "$fail" -ne 0 ]; then
  echo "check_no_internal: unstage the files or lines above (internal files stay on disk, ignored)." >&2
  exit 1
fi
exit 0
