# rattle-mode

Emacs major mode for Rattle (`.rt`) files.

## Installation

Clone this repository into `~/.emacs.d/rattle-mode/` and add one of the
following to your init file.

### With use-package

```elisp
(use-package rattle-mode
  :load-path "~/.emacs.d/rattle-mode"
  :mode "\\.rt\\'")
```

### Manually

```elisp
(add-to-list 'load-path "~/.emacs.d/rattle-mode")
(require 'rattle-mode)
```

## Tests

```sh
emacs -Q --batch -L . -l rattle-mode-test.el -f ert-run-tests-batch-and-exit
```
