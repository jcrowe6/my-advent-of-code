#!/usr/bin/env bash
# Usage: init_day.sh <day> [language]   (language defaults to python)
#
# Creates <repo_root>/<current year>/dayNN with blank problem1.input and
# test.input, plus templates/solver_template.<ext> copied as solver1.<ext>.
# Silent on success; on failure prints an error + usage and exits 1.


# Errors go to fd 3, which is the caller's stderr; everything else is silenced.
_aoc_fail() {
  printf 'error: %s\nusage: init_day.sh <day> [language]   (languages: python, haskell)\n' "$1" >&3
  return 1
}

_aoc_init_day() {
  local day=$1 lang=${2:-python}
  local -A ext=(
    [python]=py
    [haskell]=hs
  )

  [[ -n $day ]] || { _aoc_fail "missing day number"; return; }
  [[ $day =~ ^[0-9]+$ ]] || { _aoc_fail "day must be a number, got '$day'"; return; }
  [[ -n ${ext[$lang]} ]] || { _aoc_fail "unknown language '$lang'"; return; }

  local root year dir template
  root=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd) || { _aoc_fail "could not find repo root"; return; }
  year=$(date +%Y)
  dir=$(printf '%s/%s/day%02d' "$root" "$year" "$((10#$day))")
  template="$root/templates/solver_template.${ext[$lang]}"

  [[ -f $template ]] || { _aoc_fail "template not found: $template"; return; }
  mkdir -p "$dir" && cd "$dir" || { _aoc_fail "could not create $dir"; return; }
  touch problem1.input test.input || { _aoc_fail "could not create input files in $dir"; return; }
  [[ -e solver1.${ext[$lang]} ]] || cp "$template" "solver1.${ext[$lang]}" \
    || { _aoc_fail "could not copy $template"; return; }
}

_aoc_init_day "$@" 3>&2 >/dev/null 2>&1
