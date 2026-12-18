# export_site.R
#
# Builds the website with the workshop apps. Each Shiny app is exported with shinylive, so that
# it runs in the browser of the student (webR): no R server is needed, and uploaded data stay on
# the student's computer. The result is the folder docs/, which GitHub Pages serves.
#
# Run from the root of the repository (the folder that contains this file):
#   source("export_site.R")
#
# Needs once: install.packages(c("shinylive", "httpuv"))
#
# What the script does
#   1. Checks the packages and the app files (they must exist and be valid R code).
#   2. Removes the old docs/ folder and exports every app into docs/<subdir>/.
#   3. Adds <meta name="robots" content="noindex, nofollow"> to every page, so that search
#      engines leave the pages out. This is not a protection: anyone with the link can open them.
#      Adds the tab icon site/favicon.svg to every page (if that file exists).
#   4. Copies the start page site/index.html to docs/index.html and fills in the date. Other files
#      in site/ (such as favicon.svg) are copied as they are.
#   5. Adds docs/.nojekyll (GitHub Pages then serves all files as they are) and docs/versions.txt.
#
# Test locally afterwards with:
#   httpuv::runStaticServer("docs")
# (Opening docs/index.html by double-clicking does not work: shinylive needs a web server.)

# ---- Settings ----------------------------------------------------------------

# The apps: source file in apps/ and the folder name in the website (= the end of the web address)
apps <- list(
  list(source = "apps/descriptives_app_design.R",   subdir = "descriptives"),
  list(source = "apps/data_integrity_app_design.R", subdir = "data-integrity")
)

site_dir   <- "docs"              # folder that GitHub Pages serves
start_page <- "site/index.html"   # source of the start page

# Language in which the exported apps open: "nl" or "en" changes the line default_lang <- ... in
# the exported copy only; NULL keeps the setting in the source file. The source files in apps/
# are never changed. The published apps open in Dutch, like the start page; students can still
# switch to English with the EN/NL switch in each app.
app_default_lang <- "nl"

# Packages that are known to work in these apps under shinylive. Another package gives a warning:
# check then that it works in webR before you use it in a workshop.
known_packages <- c("shiny", "bslib", "ggplot2", "grid", "stats", "utils", "grDevices")

# ---- Checks ------------------------------------------------------------------

for (p in c("shinylive", "httpuv")) {
  if (!requireNamespace(p, quietly = TRUE))
    stop("Package '", p, "' is missing. Install it with install.packages(\"", p, "\").", call. = FALSE)
}
if (!file.exists(start_page)) stop("Start page not found: ", start_page, call. = FALSE)

for (a in apps) {
  if (!file.exists(a$source)) stop("App file not found: ", a$source, call. = FALSE)
  # Valid R code? A syntax error is found here, not in the browser of the students.
  tryCatch(parse(a$source, encoding = "UTF-8"),
           error = function(e) stop("R code in ", a$source, " cannot be read:\n", conditionMessage(e), call. = FALSE))
  # Which packages does the app load?
  code <- readLines(a$source, warn = FALSE, encoding = "UTF-8")
  code_nc <- sub("#.*$", "", code)   # leave out comments
  used <- unique(c(
    sub(".*(library|require)\\(([A-Za-z0-9.]+)\\).*", "\\2",
        unlist(regmatches(code_nc, gregexpr("(library|require)\\([A-Za-z0-9.]+\\)", code_nc)))),
    unlist(regmatches(code_nc, gregexpr("[A-Za-z][A-Za-z0-9.]*(?=::)", code_nc, perl = TRUE)))))
  unknown <- setdiff(used, known_packages)
  if (length(unknown))
    warning(a$source, " uses package(s) not in the list known to work: ", paste(unknown, collapse = ", "),
            ". Test the app in the browser before a workshop.", call. = FALSE, immediate. = TRUE)
  if (!is.null(app_default_lang) &&
      !any(grepl("^default_lang\\s*<-", code)))
    warning(a$source, ": no line 'default_lang <- ...' found; the language setting is not changed.",
            call. = FALSE, immediate. = TRUE)
}

# ---- Export ------------------------------------------------------------------

# Start from an empty docs/ folder, so that no old files stay behind. A local test server that is
# still running (httpuv::runStaticServer) is stopped first.
try(httpuv::stopAllServers(), silent = TRUE)
unlink(site_dir, recursive = TRUE, force = TRUE)
left <- list.files(site_dir, recursive = TRUE, all.files = TRUE, no.. = TRUE)
if (length(left))
  stop("The folder ", site_dir, "/ could not be emptied (", length(left), " files are left, e.g. ", left[1],
       "). A program may still be using it: close File Explorer windows on this folder, pause OneDrive ",
       "or Dropbox if the repository is in such a folder, and run this script again.", call. = FALSE)
dir.create(site_dir, showWarnings = FALSE)

# Lines for the <head> of every page: noindex for search engines, and the tab icon. The names are
# the text that shows that a page already has the line.
favicon <- file.path(dirname(start_page), "favicon.svg")
head_lines <- function(icon_href) {
  out <- c('name="robots"' = '<meta name="robots" content="noindex, nofollow">')
  if (file.exists(favicon))
    out['rel="icon"'] <- sprintf('<link rel="icon" href="%s" type="image/svg+xml">', icon_href)
  out
}
add_head <- function(file, lines) {
  html <- readLines(file, warn = FALSE, encoding = "UTF-8")
  lines <- lines[!vapply(names(lines), function(m) any(grepl(m, html, fixed = TRUE)), logical(1))]
  if (!length(lines)) return(invisible())
  i <- grep("<head[^>]*>", html)[1]
  if (is.na(i)) { warning("No <head> in ", file, "; noindex and icon not added.", call. = FALSE); return(invisible()) }
  html <- append(html, paste0("    ", unname(lines)), after = i)
  writeLines(html, file, useBytes = TRUE)
}

mismatch <- list()   # packages whose installed version differs from the WebAssembly version

for (a in apps) {
  message("\n---- Exporting ", a$source, " to ", file.path(site_dir, a$subdir), " ----")
  tmp <- file.path(tempdir(), paste0("app_", a$subdir))
  unlink(tmp, recursive = TRUE)
  dir.create(tmp)
  code <- readLines(a$source, warn = FALSE, encoding = "UTF-8")
  if (!is.null(app_default_lang))
    code <- sub('^default_lang\\s*<-\\s*"[a-z]+"', sprintf('default_lang <- "%s"', app_default_lang), code)
  writeLines(code, file.path(tmp, "app.R"), useBytes = TRUE)
  # shinylive decides which packages to put in the website from the packages installed here.
  # If an installed package is older than its WebAssembly version, a newer dependency can be
  # missing (e.g. ggplot2 4 needs S7) and the app does not start in the browser. These warnings
  # are collected and summarised at the end.
  withCallingHandlers(
    shinylive::export(tmp, site_dir, subdir = a$subdir),
    warning = function(w) {
      msg <- conditionMessage(w)
      if (grepl("version mismatch", msg, ignore.case = TRUE)) {
        pkg <- sub(".*mismatch for ([A-Za-z0-9.]+).*", "\\1", msg)
        ver <- regmatches(msg, gregexpr("[Vv]ersion: [0-9.-]+", msg))[[1]]
        mismatch[[pkg]] <<- paste(pkg, paste(sub("[Vv]ersion: ", "", ver), collapse = " here, WebAssembly "))
        invokeRestart("muffleWarning")
      }
    })
  add_head(file.path(site_dir, a$subdir, "index.html"), head_lines("../favicon.svg"))
  unlink(tmp, recursive = TRUE)
}

# ---- Start page, .nojekyll and versions ----------------------------------------

page <- readLines(start_page, warn = FALSE, encoding = "UTF-8")
page <- gsub("{{BUILD_DATE}}", format(Sys.Date(), "%Y-%m-%d"), page, fixed = TRUE)
writeLines(page, file.path(site_dir, "index.html"), useBytes = TRUE)
add_head(file.path(site_dir, "index.html"), head_lines("favicon.svg"))   # normally already there

# Other files of the start page, such as favicon.svg, are copied as they are
for (f in setdiff(list.files(dirname(start_page), recursive = TRUE), basename(start_page))) {
  dir.create(dirname(file.path(site_dir, f)), recursive = TRUE, showWarnings = FALSE)
  file.copy(file.path(dirname(start_page), f), file.path(site_dir, f), overwrite = TRUE)
}

file.create(file.path(site_dir, ".nojekyll"))

writeLines(c(
  paste("Built:", format(Sys.time(), "%Y-%m-%d %H:%M")),
  paste("R:", R.version.string),
  paste("shinylive (R package):", as.character(utils::packageVersion("shinylive"))),
  paste("shinylive assets:", tryCatch(shinylive::assets_version(), error = function(e) "unknown")),
  paste("Apps:", paste(vapply(apps, function(a) paste0(a$subdir, " <- ", a$source), ""), collapse = "; "))
), file.path(site_dir, "versions.txt"))

# ---- Summary -----------------------------------------------------------------

files <- list.files(site_dir, recursive = TRUE, all.files = TRUE)
size  <- sum(file.size(file.path(site_dir, files))) / 1024^2
big   <- files[file.size(file.path(site_dir, files)) > 50 * 1024^2]
message(sprintf("\nDone: %d files, %.0f MB in %s/.", length(files), size, site_dir))
if (length(big)) warning("Files larger than 50 MB (GitHub refuses files over 100 MB): ",
                         paste(big, collapse = ", "), call. = FALSE)
mismatch[["lattice"]] <- NULL   # not used by the apps; updated together with R itself
if (length(mismatch)) {
  warning("Installed packages differ from the versions that run in the browser:\n  ",
          paste(unlist(mismatch), collapse = "\n  "),
          "\nThe apps may not start in the browser (e.g. 'there is no package called ...'). Update them:\n",
          "  install.packages(c(", paste0('"', names(mismatch), '"', collapse = ", "), "))\n",
          "then restart R (Session > Restart R) and run this script again.", call. = FALSE)
} else {
  message("Package versions match the WebAssembly versions.")
}
message("Test locally with:  httpuv::runStaticServer(\"", site_dir, "\")")
