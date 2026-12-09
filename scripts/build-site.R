if (!file.exists("report.Rmd") || !dir.exists("docs/assets")) {
  stop("Run Rscript scripts/build-site.R from the project root.")
}

style_report <- function(report) {
  nav <- paste(c(
    '<a class="study-report-skip" href="#report-content">Skip to report</a>',
    '<header class="project-header"><nav class="project-nav" aria-label="Project navigation">',
    '<div class="project-identity">',
    '<a class="project-brand" href="index.html">Birth Weight Study</a>',
    '<a class="project-source" href="https://github.com/yikailu6/p8105-final">GitHub</a>',
    '</div><div class="project-links">',
    '<a href="index.html">Home</a>',
    '<a href="findings.html">Findings</a>',
    '<a href="methods.html">Data &amp; methods</a>',
    '<a href="report.html" aria-current="page">Full report</a>',
    '</div></nav></header>'
  ), collapse = "\n")

  assets <- paste(c(
    '<meta name="theme-color" content="#15251f">',
    '<link rel="stylesheet" href="assets/navigation.css">',
    '<link rel="stylesheet" href="assets/report.css">',
    '<script src="assets/report-layout.js" defer></script>',
    '</head>'
  ), collapse = "\n")

  styled <- sub("</head>", assets, report, fixed = TRUE)
  styled <- sub("<body>", paste("<body>", nav, sep = "\n"), styled, fixed = TRUE)
  styled <- sub(
    '<div class="container-fluid main-container">',
    '<div class="container-fluid main-container" id="report-content" role="main" tabindex="-1">',
    styled,
    fixed = TRUE
  )
  stopifnot(grepl('id="report-content"', styled, fixed = TRUE))
  writeLines(styled, "docs/report.html", useBytes = TRUE)
}

read_report <- function(path) {
  paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
}

if (identical(commandArgs(trailingOnly = TRUE), "--layout-only")) {
  style_report(read_report("report.html"))
  message("Updated the website layout for the existing rendered report.")
  quit(save = "no")
}

if (!rmarkdown::pandoc_available()) {
  rstudio_tools <- "/Applications/RStudio.app/Contents/Resources/app/quarto/bin/tools"
  rstudio_arch <- if (Sys.info()[["machine"]] == "arm64") "aarch64" else "x86_64"
  pandoc_dir <- file.path(rstudio_tools, rstudio_arch)
  if (file.exists(file.path(pandoc_dir, "pandoc"))) {
    Sys.setenv(RSTUDIO_PANDOC = pandoc_dir)
    invisible(rmarkdown::find_pandoc(cache = FALSE))
  }
}

work <- tempfile("birth-weight-report-")
dir.create(work)
report_data <- new.env()
rendered <- rmarkdown::render(
  "report.Rmd",
  output_file = "report.html",
  output_dir = work,
  envir = report_data,
  quiet = TRUE
)

groups <- merge(
  report_data$lbw_summary,
  report_data$weight_summary[, c("smoked_trimester1", "mean_weight_g")],
  by = "smoked_trimester1",
  sort = FALSE
)

cleaning <- report_data$cleaning_summary
age <- report_data$age_results_ci
models <- report_data$performance[, c("model", "test_births", "rmse")]
stopifnot(
  nrow(groups) == 2, nrow(age) == 30, nrow(models) == 3,
  sum(groups$total_births) == sum(cleaning$eligible_births),
  all(age$lower_95 <= age$adjusted_pct & age$adjusted_pct <= age$upper_95),
  all(models$test_births == cleaning$eligible_births[cleaning$year == 2025])
)

study <- list(
  sample = list(
    original = sum(cleaning$total_births),
    eligible = sum(cleaning$eligible_births),
    excluded = sum(cleaning$excluded_births),
    by_year = cleaning[, c("year", "eligible_births")]
  ),
  groups = groups,
  age = age,
  models = models
)

report <- read_report(rendered)
stopifnot(
  grepl("<h3>Question 2 Summary</h3>", report, fixed = TRUE),
  grepl("<h2>Question 3: Prediction of Low Birth Weight</h2>", report, fixed = TRUE),
  grepl("<h3>Training and Test Sets</h3>", report, fixed = TRUE)
)

writeLines(report, "report.html", useBytes = TRUE)
style_report(report)
writeLines(
  paste0("window.studyData = ", jsonlite::toJSON(study, auto_unbox = TRUE, digits = 12), ";"),
  "docs/assets/study-data.js", useBytes = TRUE
)
unlink(work, recursive = TRUE)
message("Rendered the report and exported site values from the same R session.")
