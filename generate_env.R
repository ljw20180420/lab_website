rix::rix(
  r_ver = "frozen-edge",
  r_pkgs = c(
    "languageserver",
    "lintr",
    "jgd",
    "devtools",
    "tidyverse",
    "shiny",
    "this.path"
  ),
  system_pkgs = c("arf", "quarto"),
  git_pkgs = NULL,
  ide = "none",
  project_path = ".",
  overwrite = TRUE,
  print = TRUE
)
