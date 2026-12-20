# rattle-mode

Emacs major modes for Rattle (`.rt`) and AnTT (`.antt`).

## Installation

Clone this repository into `~/.emacs.d/rattle-mode/` and add one of the
following to your init file.

### With use-package

```elisp
(use-package rattle-mode
  :load-path "~/.emacs.d/rattle-mode"
  :mode (("\\.rt\\'" . rattle-mode)
         ("\\.antt\\'" . rattle-antt-mode)))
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
