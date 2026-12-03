#!/usr/bin/env bash

tput_c() { tput "$@" 2>/dev/null; }

c_main="$(tput_c setaf 0)$(tput_c setab 2)"
c_green="$(tput_c setaf 2)"
c_red="$(tput_c setaf 1)"
c_yellow="$(tput_c setaf 3)"
c_reset="$(tput_c sgr0)"

passed() {
    echo
    echo "${c_main} lint ${c_reset}${c_green} ${linter} passed${c_reset}"
    echo
}

error() {
    echo
    echo "${c_main} lint ${c_reset}${c_red} ${linter} failed${c_reset}"
    echo
}

skipped() {
    echo
    echo "${c_main} lint ${c_reset}${c_yellow} ${linter} skipped${c_reset}"
    echo
}

linter="shellcheck"
if command -v shellcheck &> /dev/null; then
    if SHELLCHECK_OPTS="-e SC1090 -e SC1091 -e SC2034" \
        shellcheck \
        dot_local/bin/* \
        utils/*.sh; then
    passed
    else
        error
    fi
else
    skipped
fi
