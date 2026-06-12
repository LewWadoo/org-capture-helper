# Project Guidelines

This repository contains a small Emacs Lisp library used for building complex `org-capture` templates. Agents operating here should be aware of the following patterns and workflows.

## Code Style

- **Language:** Emacs Lisp (`.el` files) with `lexical-binding` enabled at the top of each source file.
- **Naming:** Public functions and variables are prefixed with `org-capture-helper-` (some helper functions used internally drop the prefix in tests). Test files use the same prefix and start with `test-`.
- **Documentation:** Every function must have a proper docstring. Comments in source and tests are used liberally to explain intent.
- **Formatting:** Follow existing indentation and quoting conventions. Use `with-temp-buffer`, `let`, `dolist`, etc. to match idiomatic Emacs Lisp from the repo.

## Architecture

- Single primary source: `org-capture-helper.el`.
- Tests in `test-org-capture-helper.el` using ERT (Emacs Lisp Regression Testing).
- Makefile orchestrates compilation, linting, and tests.
- The library adds helper utilities for `org-mode`/`org-capture` templates (insertion of todos, conditional tasks, etc.).
- There are no external dependencies beyond Emacs built‑ins (`org`, `org-capture`).

## Build and Test

Perform actions from the project root or the directory containing the Makefile.

```sh
# compile and run all tests
make all
# compile only
make compile
# run tests
make test          # batch mode
make test-interactive
# lint the code (compile with warnings treated as errors)
make lint
# watch files for changes (requires `entr`)
make watch
```

Agents should try the `make test` recipe before proposing changes to ensure nothing breaks.

## Project Conventions

- Use `provide` at end of source file and `require` in tests.
- Avoid side effects when the library is loaded; most functions return strings or modify a buffer via `with-temp-buffer`.
- When adding new helpers, update the README and tests accordingly.
- Tests often create temporary org buffers via macros like `with-test-org-buffer` and rely on `test-normalize-whitespace`.

## Integration Points

- This code is plugged into Emacs via `load-path` or explicit `load-file`. No other systems interact with it.
- Org capture templates reference these helpers using `%()` constructs; see README for examples.

## Security

- There are no network calls or sensitive data handling. Focus is on correctness and robustness of buffer manipulation.

---

Agents should read `org-capture-helper.el`, `test-org-capture-helper.el`, and the Makefile for concrete examples. When editing, mimic existing style and run `make test` to confirm.
