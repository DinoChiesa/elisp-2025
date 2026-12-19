# Local Emacs Configuration (`~/elisp`)

Personal Emacs configuration (`emacs.el`) and modular `dc-*.el` utility libraries for Windows and Linux.

## Testing

Testing is intentionally lightweight and focused on pure logic and cross-platform helpers (path normalization, text/regex transforms, package cleanup) where silent failures are most likely. UI, hooks, and interactive plumbing are not unit-tested.

All tests live in `tests-for-local-elisp.el` using Emacs's built-in ERT framework.

### Running tests

**Interactively in Emacs:**
```
M-x load-file RET ~/elisp/tests-for-local-elisp.el RET
M-x ert RET dc-test/ RET
```
Use `dc-test/paths-`, `dc-test/edit-`, or `dc-test/utils-` to run a single module's tests.

**From the shell via `emacsclient`:**
```sh
emacsclient --eval '
(progn
  (load "c:/users/dpchi/elisp/tests-for-local-elisp.el" nil t)
  (ert-run-tests-batch "dc-test/"))'
```
