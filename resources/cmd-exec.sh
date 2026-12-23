#!/usr/bin/env bash
#
# Wrapper used by Shell::DSL to set up a command's I/O before exec'ing it.
# Usage: cmd-exec.sh COMMAND [ARGS...]
#
# Inputs, all optional, passed via environment variables (and removed from
# the environment before the command is exec'ed):
#
#   SHELL_DSL_STDIN      FD to use as the command's standard input
#   SHELL_DSL_STDOUT     FD to use as the command's standard output
#   SHELL_DSL_REDIRECTS  user specified I/O redirections, in Bash syntax,
#                        already quoted by Shell::DSL
#   SHELL_DSL_CLOSE      space separated FDs to close (before applying the
#                        user redirections)
#
# Works with Bash 3.2 (macOS) and newer.
#
set -ef

is-fd() { [[ $1 =~ ^[0-9]+$ ]] || { echo "Shell::DSL: invalid fd: '$1'" >&2; exit 126; }; }

if [[ ${SHELL_DSL_STDIN-} ]]; then
    is-fd "$SHELL_DSL_STDIN"
    eval "exec 0<&$SHELL_DSL_STDIN"
fi
if [[ ${SHELL_DSL_STDOUT-} ]]; then
    is-fd "$SHELL_DSL_STDOUT"
    eval "exec 1>&$SHELL_DSL_STDOUT"
fi
for fd in ${SHELL_DSL_CLOSE-}; do
    is-fd "$fd"
    eval "exec $fd>&-"
done
if [[ ${SHELL_DSL_REDIRECTS-} ]]; then
    eval "exec $SHELL_DSL_REDIRECTS"
fi

unset -v SHELL_DSL_STDIN SHELL_DSL_STDOUT SHELL_DSL_REDIRECTS SHELL_DSL_CLOSE fd
unset -f is-fd
command -v -- "$1" >/dev/null || { echo "Shell::DSL: $1: command not found" >&2; exit 127; }
exec "$@"
