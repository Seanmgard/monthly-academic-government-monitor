# Optional. Edit Note/Front_page.md and, if needed, Note/Table_labels.csv.
# Use Status = Reviewed after checking the copy, figures and paper links.
run_folder <- NULL  # Latest live output. Use "example/Current" for the saved example.
source("R/load.R", encoding = "UTF-8")
release <- finish_note(directory = run_folder)
print(release$directory)

