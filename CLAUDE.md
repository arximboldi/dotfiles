# dotfiles

Each top-level directory is a GNU stow package (`stow <package>` from here).

## Emacs

Name everything the config defines with an `@` prefix (see the header of
`emacs/.emacs.d/init.el`):

- `@foo`: interactive commands only, so `M-x @` lists exactly them
- `@-foo`: other functions, macros and variables used across the config
- `@--foo`: internals of one feature (helpers, advice, hook functions)

Never use `my/` or unprefixed names. Files vendored in `emacs/.emacs.d/lisp/`
keep their own names.
