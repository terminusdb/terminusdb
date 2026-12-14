#!/usr/bin/env bash

set -euo pipefail

die() {
  echo >&2 -e "${1-}"
  exit 1
}

parse_param() {
  local release="${1-}"
  case "$release" in
    stable | devel)
      [ "${RUNNER_OS:-}" = "Linux" ] || die "Unsupported: '$release' on '${RUNNER_OS:-}'"
      ;;
    homebrew)
      [ "${RUNNER_OS:-}" = "macOS" ] || die "Unsupported: '$release' on '${RUNNER_OS:-}'"
      ;;
    *)
      die "Unexpected argument: '$release'"
      ;;
  esac
}

do_install() {
  local release="${1-}"
  case "$release" in
    stable | devel)
      # Install swipl from PPA: https://www.swi-prolog.org/build/PPA.html
      sudo apt-get update
      sudo apt-get install -y software-properties-common python3-launchpadlib
      sudo apt-add-repository -y "ppa:swi-prolog/$release"
      # Launchpad can advertise an empty amd64v3 index for a PPA whose packages are amd64.
      if apt-config dump | grep -q '^APT::Architecture-Variants.*amd64v3'; then
        for sources_file in /etc/apt/sources.list.d/*.sources; do
          [ -e "$sources_file" ] || continue
          grep -q '^URIs:.*swi-prolog' "$sources_file" || continue
          sudo sed -i '/^URIs:.*swi-prolog/a Architectures: amd64' "$sources_file"
        done
      fi
      sudo apt-get update
      sudo apt-get install -y swi-prolog
      [ "$(which swipl)" = "/usr/bin/swipl" ] || die "swipl command not found"
      ;;
    homebrew)
      # Install swipl from Homebrew: https://www.swi-prolog.org/build/macos.html
      brew install swi-prolog
      [ "$(which swipl)" = "/opt/homebrew/bin/swipl" ] || die "swipl command not found"
      ;;
    *)
      die "Unexpected release: '$release'"
      ;;
  esac
}

parse_param "${1-}"
do_install "${1-}"

swipl -q -g "(current_prolog_flag(version_data, swi(Major,_,_,_)), Major >= 11 -> halt(0) ; halt(1))" \
  || die "swipl 11 or later is required"

echo -n "Installed: "
swipl --version
