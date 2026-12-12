(autolith-asdf:defskill
 :name (if (member :rename-extra *features*) "new" "old")
 :description "Second file."
 :instructions "Record a skill.")

(when (member :fail-extra *features*)
  (error "Failed after recording a skill."))
