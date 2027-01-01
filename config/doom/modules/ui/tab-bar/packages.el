;;; ui/tab-bar/packages.el -*- lexical-binding: t; no-byte-compile: t; -*-

(package! tab-bar :type 'built-in)
(if (modulep! +bufferlo)
    (package! bufferlo :pin "82d9e53e6459eb9f34eebc672ab050f1f877f87c"
      :recipe (:host github :repo "florommel/bufferlo"))
  (package! tabspaces :pin "2bfb7361b8d82f660eca8bd2e131b5ca53d56916"))
(package! activities :pin "5025962126d140a7e26d36c3a2750bf4ff0bfd45"
  :recipe (:host github :repo "alphapapa/activities.el"))
