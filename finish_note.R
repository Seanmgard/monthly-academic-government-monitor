# Optional. Edit Note/Slide_text.csv for the PDF and PowerPoint.
# Front_page.md and Table_labels.csv edit the companion Word and HTML brief.
# In Note/Front_page.md use Status = Reviewed after checking the copy, figures and paper links.
run_folder <- NULL  # Latest live output. Use "example/Current" for the saved example.
source("R/load.R", encoding = "UTF-8")
release <- finish_note(directory = run_folder)
print(release$directory)

