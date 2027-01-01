#!/bin/sh
# Start Emacs with this package and its dependencies managed by Cask.
# Your regular Emacs configuration is not loaded.
#
# Usage: scripts/dev-emacs.sh [EMACS-OPTION...]
#   e.g. scripts/dev-emacs.sh -nw
set -eu

cd "$(dirname "$0")/.."

if ! command -v cask >/dev/null 2>&1; then
    echo "Cask is not found.  See https://github.com/cask/cask" >&2
    exit 1
fi

# Install the dependencies if needed.
make cask

# The credentials and this file are kept in .cask/, which Git ignores.
GTASKS_TEST_FILE="$PWD/.cask/gtasks-test.org"
export GTASKS_TEST_FILE
if [ ! -e "$GTASKS_TEST_FILE" ]; then
    echo "* TODO 同期テスト" > "$GTASKS_TEST_FILE"
fi

exec cask emacs -Q -L . \
     --eval "(setq load-prefer-newer t epg-pinentry-mode 'loopback)" \
     -l org-sync-gtasks.el \
     --eval '(setq org-sync-gtasks-mode-line-show-email t)' \
     --eval '(org-sync-gtasks-mode-line-mode 1)' \
     --eval '(global-set-key (kbd "C-c g") (quote org-sync-gtasks))' \
     --eval '(setq org-agenda-files (list (getenv "GTASKS_TEST_FILE")))' \
     --eval '(find-file (getenv "GTASKS_TEST_FILE"))' \
     "$@"
