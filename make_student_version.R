## Writes the fill-in copies for students (space_jammed_student.qmd and
## space_jammed_appendix_student.qmd) by deleting every answer-key block
## (a fenced div with the class .key-only). Edit the source files, never the
## student files: they are overwritten each run.
## Usage (from this folder): Rscript make_student_version.R
make_student <- function(source_file, student_file) {
lines <- readLines(source_file, warn = FALSE)
keep <- rep(TRUE, length(lines))

# 1. Drop solution blocks (counting nested ::: fences)
i <- 1
while (i <= length(lines)) {
  if (grepl("^:::+ *\\{\\.key-only", lines[i])) {
    depth <- 0
    j <- i
    repeat {
      if (j > length(lines))
        stop("Solution block starting at line ", i, " is never closed: check its ::: fences.")
      # Fences may be ::: or longer (RStudio's visual editor writes ::::).
      if (grepl("^:{3,}[[:space:]]*[^:[:space:]]", lines[j])) depth <- depth + 1      # opening fence
      else if (grepl("^:{3,}\\s*$", lines[j])) depth <- depth - 1      # closing fence
      keep[j] <- FALSE
      if (depth == 0) break
      j <- j + 1
    }
    if (j < length(lines) && lines[j + 1] == "") keep[j + 1] <- FALSE  # blank line after
    i <- j + 1
  } else i <- i + 1
}

# Instructor comments in the YAML header (lines starting with #) are not for students
yaml_end <- which(lines == "---")[2]
keep[seq_len(yaml_end)][grepl("^#", lines[seq_len(yaml_end)])] <- FALSE

out <- sub('^title: "(.*)"$', 'title: "\\1 (student version)"', lines[keep])
writeLines(out, student_file)
cat("Wrote", student_file, "(", sum(!keep), "lines removed )\n")
}

make_student("space_jammed.qmd", "space_jammed_student.qmd")
make_student("space_jammed_appendix.qmd", "space_jammed_appendix_student.qmd")
