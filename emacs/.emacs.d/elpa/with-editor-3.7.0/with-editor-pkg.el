;; -*- no-byte-compile: t; lexical-binding: nil -*-
(define-package "with-editor" "3.7.0"
  "Use the Emacsclient as $EDITOR."
  '((emacs    "28.1")
    (compat   "31.1")
    (cond-let "1.1")
    (llama    "1.0"))
  :url "https://github.com/magit/with-editor"
  :commit "160c8cfe18caf162b766ce178259dc99609a567c"
  :revdesc "v3.7.0-0-g160c8cfe18ca"
  :keywords '("processes" "terminals")
  :authors '(("Jonas Bernoulli" . "emacs.with-editor@jonas.bernoulli.dev"))
  :maintainers '(("Jonas Bernoulli" . "emacs.with-editor@jonas.bernoulli.dev")))
