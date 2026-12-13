# dotfiles

Each top-level directory is a GNU stow package (`stow <package>` from here).

## Emacs

Name everything the config defines with an `@` prefix (see the header of
`emacs/.emacs.d/init.el`):

- `@foo`: commands, functions, macros and variables meant to be used from
  elsewhere (M-x, keys, snippets, other init files)
- `@--foo`: internals of one feature, of any kind (helpers, advice, hook
  functions)

Never use `my/`, a single `@-`, or unprefixed names. Files vendored in `emacs/.emacs.d/lisp/`
keep their own names.
