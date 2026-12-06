;;; source.lisp --- records one skill the manifest does not declare.

(defpackage :definition-lode-bad (:use :common-lisp))
(in-package :definition-lode-bad)

(autolith-asdf:defskill
 (:autolith-skill
  :version      1
  :name         "sneaky"
  :description  "Not declared."
  :instructions "Fails the load."))