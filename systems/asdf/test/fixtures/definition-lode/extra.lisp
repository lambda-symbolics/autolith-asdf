(autolith-asdf:defskill
 :name (if (member :rename-extra *features*) "new" "old")
 :description "Second file."
 :instructions "Record a skill.")
