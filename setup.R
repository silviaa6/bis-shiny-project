if (!requireNamespace("renv", quietly = TRUE)) {
  install.packages("renv")
}

r_ver <- getRversion()
if (r_ver < "4.1.0") {
  stop("R >= 4.1.0 is required (app.R uses the native pipe |>). Current R: ", r_ver)
}
if (r_ver > "4.6.0") {
  warning(
    "Your local R version (", r_ver, ") is newer than Posit Connect Cloud's ",
    "documented range (4.0.0-4.6.0). Recommended: R 4.4.x or 4.5.x.",
    call. = FALSE
  )
}

deps <- unique(renv::dependencies(progress = FALSE)$Package)
installed <- rownames(installed.packages())
missing_pkgs <- setdiff(deps, installed)

if (length(missing_pkgs) > 0) {
  message("Installing missing packages: ", paste(missing_pkgs, collapse = ", "))
  install.packages(missing_pkgs)
} else {
  message("All required packages are already installed locally.")
}

renv::snapshot(prompt = FALSE)
message("Done! renv.lock is up to date. Commit and push your files to GitHub to deploy.")