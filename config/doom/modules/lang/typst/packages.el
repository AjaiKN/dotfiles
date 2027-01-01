;;; lang/typst/packages.el -*- lexical-binding: t; no-byte-compile: t; -*-

(package! typst-ts-mode :pin "5fc2e73e0391903272509452d5c12e3104face99"
  :recipe (:type git :host codeberg :repo "meow_king/typst-ts-mode"
           ;; TODO: PR to fix: Symbol's function definition is void: define-compilation-mode
           :build (:not autoloads)))

(package! typst-preview :pin "c26dfde94c5c51cce61566b1d9f2b32fb6cb53d7"
  :recipe (:host github :repo "havarddj/typst-preview.el"))
