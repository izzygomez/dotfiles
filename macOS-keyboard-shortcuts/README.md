# macOS Keyboard Shortcuts

Custom keyboard shortcuts providing system-wide & app-specific shortcuts across macOS.

## Overview

This directory contains two complementary configuration systems to ensure consistent keyboard behavior across all applications:

- **Karabiner-Elements** (`karabiner/karabiner.json`) - System-wide keyboard modifications
- **DefaultKeyBinding.dict** - Native macOS Cocoa text field bindings

Rules should be implemented in _both_ locations to maximize compatibility:

- Karabiner-Elements provides broad system-wide coverage including web browsers & non-Cocoa apps
- DefaultKeyBinding.dict provides native Cocoa support with proper text editing semantics
- Smart exclusions prevent conflicts in certain environments (Emacs GUI, iTerm2)

Exception: Emacs-style marking (Ctrl-Space) is Karabiner-only.

## Generated Emacs-style rules

The "Emacs-style" rules in `karabiner/karabiner.json` are generated. Edit
`karabiner/generate-emacs-rules.py` instead, then run the script to apply
changes:

```shell
./macOS-keyboard-shortcuts/karabiner/generate-emacs-rules.py
```

## Documentation

- [Karabiner-Elements Complex Modifications](https://karabiner-elements.pqrs.org/docs/json/complex-modifications-manipulator-definition/)
- [macOS DefaultKeyBinding.dict Reference](https://developer.apple.com/library/archive/documentation/Cocoa/Conceptual/EventOverview/TextDefaultsBindings/TextDefaultsBindings.html)
