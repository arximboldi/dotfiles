# Emacs with every package that ~/dotfiles/emacs/.emacs.d declares with
# use-package, taken from nixpkgs' package sets.  It also ships the
# `nix-emacs-packages' library, which tells the config (see early-init.el
# there) to leave package.el alone.
{ pkgs, inputs, package ? pkgs.emacs }:

let
  emacsDir = ../../../emacs/.emacs.d;

  fromUsePackage = import "${inputs.emacs-overlay}/elisp.nix" { inherit pkgs; };

  initFiles = builtins.filter
    (f: pkgs.lib.hasSuffix ".el" f)
    (builtins.attrNames (builtins.readDir "${emacsDir}/init"));

  configFiles = [ "${emacsDir}/init.el" ] ++ map (f: "${emacsDir}/init/${f}") initFiles;

  marker = epkgs: epkgs.trivialBuild {
    pname = "nix-emacs-packages";
    version = "1";
    src = pkgs.writeTextDir "nix-emacs-packages.el" ''
      ;;; nix-emacs-packages.el --- Nix provides the packages  -*- lexical-binding: t; -*-
      (provide 'nix-emacs-packages)
      ;;; nix-emacs-packages.el ends here
    '';
  };
in
fromUsePackage {
  inherit package;
  config = builtins.concatStringsSep "\n" (map builtins.readFile configFiles);
  # matches `use-package-always-ensure' in init.el
  alwaysEnsure = true;
  extraEmacsPackages = epkgs: [
    epkgs.treesit-grammars.with-all-grammars
    (marker epkgs)
  ];
}
