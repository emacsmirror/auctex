;;; contract.el --- AUCTeX style for `contract.sty' (v0.93)  -*- lexical-binding: t; -*-

;; Copyright (C) 2024--2026 Free Software Foundation, Inc.

;; Author: Arash Esbati <arash@gnu.org>
;; Maintainer: auctex-devel@gnu.org
;; Created: 2024-06-11
;; Keywords: tex

;; This file is part of AUCTeX.

;; AUCTeX is free software; you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published by the
;; Free Software Foundation; either version 3, or (at your option) any
;; later version.

;; AUCTeX is distributed in the hope that it will be useful, but WITHOUT
;; ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
;; FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License
;; for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; This file adds support for `contract.sty' (v0.93) from 2026-10-27.
;; `contract.sty' is part of TeXLive.

;;; Code:

(require 'tex)
(require 'latex)

;; Silence the compiler:
(declare-function font-latex-add-keywords "font-latex" (keywords class))
(defvar LaTeX-KOMA-font-elements)

(defconst LaTeX-contract-clause-key-val
  '(("dummy")
    ("head")
    ("nohead")
    ("notocentry")
    ("number")
    ("preskip")
    ("postskip")
    ("title")
    ("tocentry"))
  "Key=val options for the \\Clause macro.")

(defvar LaTeX-contract-DeclareNewJuraEnvironment-regexp
  '("\\\\DeclareNewJuraEnvironment{\\([^}]+\\)}"
    1 LaTeX-auto-environment)
  "Regexp for matching argument of \\DeclareNewJuraEnvironment.")

(add-hook 'TeX-update-style-hook #'TeX-auto-parse t)

(TeX-add-style-hook
 "contract"
 (lambda ()

   ;; Add the macro to the parser:
   (TeX-auto-add-regexp LaTeX-contract-DeclareNewJuraEnvironment-regexp)

   ;; Run the style hooks for `scrkbase.sty' and `keyval.sty' since some
   ;; options can only be set via \setkeys:
   (TeX-run-style-hooks "scrkbase" "keyval")

   ;; Append new font elements to `LaTeX-KOMA-font-elements':
   (let ((elts '("Clause" "contract.Clause" "parnumber" "sentencenumber")))
     (dolist (elt elts)
       (add-to-list 'LaTeX-KOMA-font-elements elt t)))

   ;; 4 Environment for Contracts
   (LaTeX-add-environments '("contract"))

   ;; 4.1 Clauses
   (TeX-add-symbols
    '("contractSetup"
      (TeX-arg-key-val (LaTeX-contract-package-options-list)))
    '("Clause"
      [TeX-arg-key-val LaTeX-contract-clause-key-val
                       nil nil ?\s])
    '("SubClause"
      [TeX-arg-key-val LaTeX-contract-clause-key-val
                       nil nil ?\s])
    "Clauseformat"

    ;; 4.2 Paragraphs
    "thepar" "parformat" "parformatseparation" "withoutparnumber"
    '("ellipsispar" ["Number of paragraphs to omit"])
    "parellipsis"

    ;; 4.3 Sentences
    "thesentence" "sentencenumberformat" "Sentence"

    ;; 6 Additional Contract Environments
    '("DeclareNewJuraEnvironment"
      TeX-arg-define-environment
      [TeX-arg-key-val (("Clause")
                        ("ClauseFont")
                        ("SubClause")
                        ("Sentence")
                        ("ClauseNumberFormat"))]
      2)

    ;; 7 Support for Different Languages
    "parname"
    "partshortname"
    "sentencename"
    "sentenceshortname")

   ;; 5 Cross References
   (let ((macs '("refL" "refS" "refN" "refClause" "refClauseN"
                 "refPar" "refParL" "refParS"
                 "refSentence" "refSentenceL" "refSentenceS" "refSentenceN")))
     (apply #'TeX-add-symbols
            (mapcar (lambda (x) (list x 'TeX-arg-ref)) macs))
     (TeX-add-symbols
      '("refParN" [TeX-arg-completing-read ("arabic" "roman")] TeX-arg-ref))
     (when (and (featurep 'font-latex)
                (eq TeX-install-font-lock 'font-latex-setup))
       (font-latex-add-keywords (mapcar (lambda (x) (list x "{")) macs)
                                'reference)
       (font-latex-add-keywords '(("refParN" "[{"))
                                'reference)))

   (LaTeX-paragraph-commands-add-locally '("Clause" "SubClause"))

   (LaTeX-add-counters "par" "sentence")

   ;; Tell RefTeX: This is semi fun since the \(Sub\)?Clause macros
   ;; don't have a mandatory argument which is needed by RefTeX in order
   ;; to parse the argument correctly, but it also better than nothing.
   ;; Emacs 32.1 has some code where RefTeX grabs the context from the
   ;; value given to the `title' key inside the optional argument.
   ;; Respect any additions to `reftex-section-levels' made by user:
   (and (bound-and-true-p reftex-mode)
        (boundp 'reftex-section-levels)
        (not (assoc "Clause" reftex-section-levels))
        (fboundp 'reftex-add-section-levels)
        (reftex-add-section-levels '(("Clause" . 3)
                                     ("SubClause" . 4))))

   ;; Fontification
   (when (and (featurep 'font-latex)
              (eq TeX-install-font-lock 'font-latex-setup))
     (font-latex-add-keywords '(("contractSetup"             "{")
                                ("ellipsispar"               "[")
                                ("DeclareNewJuraEnvironment" "{[{{"))
                              'function)
     (font-latex-add-keywords '(("Clause" "["))
                              'sectioning-3)
     (font-latex-add-keywords '(("SubClause" "["))
                              'sectioning-4)))
 TeX-dialect)

(defun LaTeX-contract-package-options-list ()
  "Return an alist of package options for contract package."
  (let ((len (mapcar (lambda (x) (concat TeX-esc (car x)))
                     (LaTeX-length-list))))
    `(("juratotoc" ("true" "false" "number"))
      ("juratocindent" ,len)
      ("juratocnumberwidth" ,len)
      ("contract")
      ("juratitlepagebreak" ("true" "false"))
      ("clausemark" ("both" "false" "forceboth" "forceright" "right"))
      ("parnumber" ("true" "false" "auto" "manual"))
      ("ref" ("long" "numeric"
              "clauseonly" "onlyclause" "ClauseOnly" "OnlyClause"
              "parlong" "longpar" "ParL"
              "parnumeric" "numericpar" "ParN"
              "paroff" "nopar"
              "parshort" "shortpar" "ParS" "sentencelong" "longsentence"
              "SentenceL"
              "sentencenumeric" "numericsentence" "SentenceN"
              "sentenceoff" "nosentence" "sentenceshort" "shortsentence"
              "SentenceS"
              "short")))))

(defun LaTeX-contract-package-options ()
  "Read the contract package options from the user."
  (TeX-read-key-val t (LaTeX-contract-package-options-list)))

;;; contract.el ends here
