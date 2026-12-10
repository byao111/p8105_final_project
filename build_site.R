if (!file.exists("p8105_final_project.Rproj")) {
  stop("Open the p8105_final_project RStudio project before running this file.")
}
if (!requireNamespace("rmarkdown", quietly = TRUE)) {
  stop("Please install rmarkdown first: install.packages('rmarkdown')")
}
rmarkdown::render_site("website")
if (!dir.exists("docs")) stop("Website output docs/ was not created.")
file.create(file.path("docs", ".nojekyll"))
message("Website built. Review docs/index.html and commit website/, build_site.R, and docs/.")
