;;; math-notes-template.el --- org header + export setup for math/physics notes  -*- lexical-binding: t; -*-

(require 'ox-latex)

;; Export to PDF via latexmk (handles multiple runs for refs/toc)
(setq org-latex-pdf-process
      '("latexmk -pdf -interaction=nonstopmode -output-directory=%o %f"))

(defconst my/org-math-preamble
  "#+LANGUAGE: en
#+OPTIONS: toc:t num:t ^:{} H:4 broken-links:mark
#+STARTUP: latexpreview entitiespretty
#+LATEX_CLASS: article
#+LATEX_CLASS_OPTIONS: [11pt,a4paper]
#+LATEX_HEADER: \\usepackage[margin=2.5cm]{geometry}
#+LATEX_HEADER: \\usepackage{amsmath,amssymb,amsthm,mathtools}
#+LATEX_HEADER: \\usepackage{physics}
#+LATEX_HEADER: \\usepackage{siunitx}
#+LATEX_HEADER: \\usepackage{tikz}
#+LATEX_HEADER: \\usepackage[hidelinks]{hyperref}
#+LATEX_HEADER: \\usepackage[capitalise,noabbrev]{cleveref}
#+LATEX_HEADER: \\theoremstyle{plain}
#+LATEX_HEADER: \\newtheorem{theorem}{Theorem}[section]
#+LATEX_HEADER: \\newtheorem{lemma}[theorem]{Lemma}
#+LATEX_HEADER: \\newtheorem{proposition}[theorem]{Proposition}
#+LATEX_HEADER: \\newtheorem{corollary}[theorem]{Corollary}
#+LATEX_HEADER: \\theoremstyle{definition}
#+LATEX_HEADER: \\newtheorem{definition}[theorem]{Definition}
#+LATEX_HEADER: \\newtheorem{example}[theorem]{Example}
#+LATEX_HEADER: \\theoremstyle{remark}
#+LATEX_HEADER: \\newtheorem*{remark}{Remark}
#+LATEX_HEADER: \\newenvironment{solution}{\\begin{proof}[Solution]}{\\end{proof}}
#+LATEX_HEADER: \\DeclareMathOperator{\\id}{id}
#+LATEX_HEADER: \\newcommand{\\R}{\\mathbb{R}}
#+LATEX_HEADER: \\newcommand{\\C}{\\mathbb{C}}
#+LATEX_HEADER: \\newcommand{\\N}{\\mathbb{N}}
#+LATEX_HEADER: \\newcommand{\\Z}{\\mathbb{Z}}
"
  "Shared LaTeX preamble for math/physics notes.")

(defconst my/org-math-lecture-body
  "* Lecture %s: %s
/Date: %s/

** Definitions

#+begin_definition
#+end_definition

** Results

#+ATTR_LATEX: :options []
#+begin_theorem
#+end_theorem

#+begin_proof
#+end_proof

** Notes

"
  "Body for one lecture: number, topic, date.")

(defconst my/org-math-homework-body
  "* Problem 1
#+begin_solution

#+end_solution

* Problem 2
#+begin_solution

#+end_solution
"
  "Body for a homework sheet.")

(defun my/org-math-header (kind title)
  "Insert a math/physics notes template at the top of the buffer.
KIND is `lecture' or `homework'. TITLE is the document title."
  (interactive
   (list (intern (completing-read "Kind: " '("lecture" "homework") nil t))
         (read-string "Title: ")))
  (goto-char (point-min))
  (insert (format "#+TITLE: %s\n#+AUTHOR: Simon\n#+DATE: \\today\n" title)
          my/org-math-preamble "\n")
  (insert (pcase kind
            ('lecture (format my/org-math-lecture-body
                              (read-string "Lecture no.: ")
                              (read-string "Topic: ")
                              (format-time-string "[%Y-%m-%d %a]")))
            ('homework my/org-math-homework-body))))

;; Optional: make `begin_theorem' etc. quick to insert with C-c C-,
(with-eval-after-load 'org
  (dolist (e '(("th" . "theorem") ("df" . "definition") ("pf" . "proof")
               ("lm" . "lemma") ("rm" . "remark") ("ex" . "example")
               ("so" . "solution")))
    (add-to-list 'org-structure-template-alist e)))

(provide 'math-notes-template)
;;; math-notes-template.el ends here
