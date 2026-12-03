;; -*- lexical-binding: t; -*-

(TeX-add-style-hook
 "refs"
 (lambda ()
   (LaTeX-add-bibitems
    "lautier2023estimating"
    "lautier2023pricing"
    "lautier2024convergence"))
 '(or :bibtex :latex))

