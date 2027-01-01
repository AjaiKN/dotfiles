;;; tools/llm-extra/packages.el -*- lexical-binding: t; no-byte-compile: t; -*-

(package! copilot :pin "3b6669b1ebec54261d48c77922859d97e97281c5"
  :recipe (:host github :repo "zerolfx/copilot.el" :files ("*.el" "dist")))

;; (package! gptel :pin "8329ee709ebf91d59a07dc13f193f173118b1ae2")
(package! evedel :pin "d979801f5f496ff20aebf4c3343bffcd0e0d3a0b")

(package! ellama :pin "ab01c00a2e10523443f483173453e3841739434b")

(package! llm :pin "a776169c1a49e18ff43802453046d4b9edfb4d53")

(package! magit-gptcommit :pin "b3ac0bfad8b06b6930dc4e35e3adefb4b6646193")

(package! chatgpt-shell :pin "83b327ba55cd116d892a9b44f00bc65543b7c22e" :disable t)
(package! shell-maker :pin "09db521f783329acdbcc742f25bfcd09dad42a3d")
(package! acp :pin "12aed56003558b0741a76c0a6636db7de55ba360")
(package! agent-shell :pin "eccffa8a024ef92376e855e3725e4848a51607cc")
(package! agent-recall :pin "3bb7e09865135265622cbdc3dc35b2d2901e14aa")
(package! agent-shell-bookmark :pin "c1eab34bff4f35bf929885ed5045c6100afcf496"
  :recipe (:host github :repo "dcluna/agent-shell-bookmark"))
(package! agent-shell-macext :pin "41e0a7d31434a0f3fe08c83d9acc45b5402bd3b7"
  :recipe (:host github :repo "cxa/agent-shell-macext"))

(package! claude-code-ide :pin "3e742ae7da47ef61091cc45d0f9e11172c376431"
  :recipe (:host github :repo "manzaltu/claude-code-ide.el"))

(package! chat :pin "a14df12bda3951e53553426629f4af7a638f6eee" :disable t
  :recipe (:host github :repo "iwahbe/chat.el"))

;; aider.el (https://github.com/tninja/aider.el) vs aidermacs (https://github.com/MatthewZMD/aidermacs):
;; - https://github.com/MatthewZMD/aidermacs/tree/0c88c2f12d1278b3753235d019bfbbb28413fa03?tab=readme-ov-file#aidermacs-vs-aiderel
;; - https://old.reddit.com/r/emacs/comments/1in88k6/aidermacs_aider_ai_pair_programming_in_emacs/
;; - https://old.reddit.com/r/emacs/comments/1j5j1s9/aidermacs_in_action_emacs_ai_pair_programming_w/
;; (package! aider)
(package! aidermacs :pin "68f55244b2013afe090c9b78c61c38177ea38d63")

(package! semext :pin "6d05e243d066c2f8b3cd44081ea31cb1c445e535"
  :recipe (:host github :repo "ahyatt/semext"))
