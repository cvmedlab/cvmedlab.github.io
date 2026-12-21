# From the CVmedLab project root in RStudio:
# source("scripts/new_post.R")
# new_post("Our new paper", category = "paper")
# Select several categories with category = c("awards", "meetings").
# Fill in the description and body, then remove "draft: true" when ready.
# For a thumbnail, save a photo beside index.qmd and uncomment the image line.

new_post <- function(title, category = "news", date = Sys.Date(),
                     slug = NULL, open = interactive()) {
  root <- file.path("news", "posts")
  if (!file.exists("_quarto.yml") || !dir.exists(root)) {
    stop("Run new_post() from the CVmedLab project root.")
  }
  valid_text <- function(x) {
    is.character(x) && length(x) > 0L && !anyNA(x) &&
      all(nzchar(trimws(x))) && !any(grepl("[[:cntrl:]]", x))
  }
  if (!valid_text(title) || length(title) != 1L) stop("Supply one headline.")
  if (!valid_text(category)) stop("Supply at least one category.")
  title <- trimws(title)
  category <- unique(tolower(trimws(category)))
  date <- as.character(date)
  if (length(date) != 1L || is.na(date) ||
      !grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", date) ||
      is.na(as.Date(date, format = "%Y-%m-%d"))) {
    stop("Use a valid date in YYYY-MM-DD format.")
  }
  if (is.null(slug)) {
    ascii <- iconv(gsub("['’]", "", title), to = "ASCII//TRANSLIT", sub = "")
    slug <- gsub("^-|-$", "", gsub("[^a-z0-9]+", "-", tolower(ascii)))
  }
  if (!valid_text(slug) || length(slug) != 1L ||
      !grepl("^[a-z0-9]+(-[a-z0-9]+)*$", slug)) {
    stop('Use a short URL name such as slug = "research-award".')
  }

  folder <- file.path(root, slug)
  path <- file.path(folder, "index.qmd")
  quote_yaml <- function(x) encodeString(enc2utf8(x), quote = '"')
  lines <- c(
    "---",
    paste("title:", quote_yaml(title)),
    paste("date:", quote_yaml(date)),
    paste0("categories: [", paste(quote_yaml(category), collapse = ", "), "]"),
    'description: "Write a one-sentence summary for the News page."',
    "draft: true",
    '# image: "photo.jpg"',
    "---", "",
    "Describe what happened, who was involved and why it matters.", "",
    "[← All news](../../index.qmd)"
  )
  if (dir.exists(folder)) stop("Folder already exists. Choose another slug or edit ", path)
  if (!dir.create(folder, showWarnings = FALSE)) stop("Could not create ", folder)
  writeLines(enc2utf8(lines), path, useBytes = TRUE)
  message("Created ", path, ". Remove draft: true when ready to publish.")
  if (isTRUE(open) && requireNamespace("rstudioapi", quietly = TRUE) &&
      rstudioapi::isAvailable()) {
    rstudioapi::navigateToFile(normalizePath(path))
  } else if (isTRUE(open) && interactive()) {
    file.edit(path)
  }
  invisible(path)
}
