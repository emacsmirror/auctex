;;; transcript.el --- AUCTeX style for `transcript.sty' (v1.0)  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Arash Esbati <arash@gnu.org>
;; Maintainer: auctex-devel@gnu.org
;; Created: 2026-12-06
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

;; This file adds support for `transcript.sty' (v1.0) from 2026-12-04.
;; `transcript.sty' is part of TeXLive.

;;; Code:

(require 'tex)
(require 'latex)

;; Silence the compiler:
(declare-function font-latex-add-keywords "font-latex" (keywords class))

(defvar LaTeX-transcript-key-val-options
  '(("caption")
    ("label")
    ("postcaption")
    ("posttext")
    ("startln"))
  "Key=val options for the transcript environment.")

(defun LaTeX-transcript-insert-turn ()
  "Insert \"Turn\" and query for the argument."
  (TeX-insert-macro "Turn"))

(TeX-add-style-hook
 "transcript"
 (lambda ()

   (TeX-run-style-hooks "marginnote")

   (TeX-add-symbols
    ;; Package options
    '("TranscriptOptions"
      (TeX-arg-key-val (LaTeX-transcript-package-options-list)))

    ;; 3 The transcript environment
    '("Turn" "Actor" TeX-arg-space)
    '("OL"   ["Pretext"] t)
    '("OL*"  ["Pretext"] t)
    '("OLS"  ["Pretext"])
    '("OLS*" ["Pretext"])
    "OLE" "OLE*"
    '("TrSkip" "Number")
    '("TTR" t)

    ;; 4 Special symbols
    "Up" "Dn" "Mark"

    ;; 7 List of Transcripts
    "listoftranscripts")

   ;; 3 The transcript environment
   (LaTeX-add-environments
    '("transcript" LaTeX-env-item-args
      [TeX-arg-key-val (lambda ()
                         (append (LaTeX-transcript-package-options-list)
                                 LaTeX-transcript-key-val-options))
                       nil nil ?\s]
      (LaTeX-env-label-as-keyval "caption")))

   ;; 5 Cross-reference convenience macros
   (let ((macs '("tref" "tlref")))
     (apply #'TeX-add-symbols
            (mapcar (lambda (x) (list x 'TeX-arg-ref)) macs))
     (apply #'TeX-add-symbols
            (mapcar (lambda (x) (list (concat x "*") 'TeX-arg-ref)) macs))
     (when (and (featurep 'font-latex)
                (eq TeX-install-font-lock 'font-latex-setup))
       (font-latex-add-keywords (mapcar (lambda (x) (list x "*{")) macs)
                                'reference)))

   (LaTeX-paragraph-commands-add-locally '("TrSkip" "TTR"))

   ;; Append transcript to `LaTeX-item-list':
   (add-to-list 'LaTeX-item-list
                '("transcript" . LaTeX-transcript-insert-turn) t)

   ;; Append Turn to `LaTeX-item-regexp':
   (unless (string-search "Turn" LaTeX-item-regexp)
     (setq-local LaTeX-item-regexp
                 (concat LaTeX-item-regexp
                         "\\|"
                         "Turn\\b"))
     (LaTeX-set-paragraph-start))

   ;; Deal with cross-referencing and tell AUCTeX:
   (unless (assoc "transcript" LaTeX-label-alist)
     (add-to-list 'LaTeX-label-alist '("transcript" . LaTeX-transcript-label) t))
   ;; Tell RefTeX: Don't add anything to RefTeX if
   ;; `LaTeX-transcript-reftex-quick-id-key' is nil:
   (when (and (bound-and-true-p reftex-mode)
              (bound-and-true-p LaTeX-transcript-reftex-quick-id-key)
              (boundp 'reftex-label-alist)
              (not (assoc "transcript" reftex-label-alist))
              (fboundp 'reftex-add-label-environments))
     (reftex-add-label-environments
      `(("transcript"
         ,LaTeX-transcript-reftex-quick-id-key
         ,LaTeX-transcript-label
         "~\\ref{%s}"
         LaTeX-keyval-caption-reftex-context-function))))
   ;; Extract the `label={key}': Do this regardless of the value of
   ;; `LaTeX-transcript-reftex-quick-id-key' since this doesn't hurt:
   (when (and (bound-and-true-p reftex-mode)
              (boundp 'reftex-label-regexps))
     (add-to-list (make-local-variable 'reftex-label-regexps)
                  (concat "\\\\begin[[:space:]]*{transcript}[[:space:]]*"
                          (LaTeX-extract-key-value-label "label" 1))
                  t))

   ;; Fontification
   (when (and (featurep 'font-latex)
              (eq TeX-install-font-lock 'font-latex-setup))
     (font-latex-add-keywords '(("TranscriptOptions" "{")
                                ("TrSkip"            "{"))
                              'function)
     (font-latex-add-keywords '("Up" "Dn" "Mark" "listoftranscripts")
                              'function-noarg)
     (font-latex-add-keywords '(("TTR"  "{"))
                              'italic-command)
     (font-latex-add-keywords '(("Turn" "{")
                                ("OL"   "*[")
                                ("OLS"  "*[")
                                ("OLE"  "*"))
                              'textual)))
 TeX-dialect)

(defun LaTeX-transcript-package-options-list ()
  "Return an alist of package options for transcript package."
  (let ((len (mapcar (lambda (x) (concat TeX-esc (car x)))
                     (LaTeX-length-list)))
        (font (mapcar (lambda (x) (concat TeX-esc x))
                      (append LaTeX-font-family LaTeX-font-series
                              LaTeX-font-shape LaTeX-font-size))))
    `(;; Spacing options
      ("beforeenv" ,len)
      ("afterenv" ,len)
      ("belowcaptionskip" ,len)
      ("abovepostcaptionskip" ,len)
      ("aboveposttextskip" ,len)
      ("widestnumber")
      ("lnskip" ,len)
      ("widestactor")
      ("actorskip" ,len)
      ;; Font setting options
      ("font" ,font)
      ("captionfont" ,font)
      ("captionlabelfont" ,font)
      ("postcaptionfont" ,font)
      ("posttextfont" ,font)
      ("lnfont" ,font)
      ("actorfont" ,font)
      ("trlfont" ,font)
      ;; Line numbering options
      ("linenumbers" ("true" "false"))
      ("padzeros" ("true" "false"))
      ("padref" ("true" "false"))
      ;; String and delimiter options
      ("transcriptname")
      ("transcriptsname")
      ("listtranscriptname")
      ("linename")
      ("linesname")
      ("actorsep")
      ("refsep")
      ("linerefsep")
      ("olstart")
      ("olend")
      ;; Typography options
      ("texligatures" ("true" "false")))))

(defun LaTeX-transcript-package-options ()
  "Read the transcript package options from the user."
  (TeX-read-key-val t (LaTeX-transcript-package-options-list)))

;;; transcript.el ends here
