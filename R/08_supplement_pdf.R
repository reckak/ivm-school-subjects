# Step 8: print the Supplementary Material (R/supplement.html) to output/supplement.pdf
#
# Run from the package root, after rendering R/supplement.qmd:
#   Rscript R/08_supplement_pdf.R
#
# - Uses a Chromium browser that is already installed (Microsoft Edge or Google Chrome) in headless mode;
#   page sizes, page breaks and landscape pages come from the print styles in R/supplement.css.
# - The browser runs with its own temporary profile in tempdir(), so a browser window that is open is not
#   affected; only the process started here is used. Nothing is downloaded or installed.
# - The HTML file is copied to tempdir() first (a browser cannot always read files inside a synced folder).

html_file <- "R/supplement.html"      # written by quarto render R/supplement.qmd
pdf_file <- "output/supplement.pdf"
dir.create(dirname(pdf_file), showWarnings = FALSE)

if (!file.exists(html_file)) stop("Not found: ", html_file, ". Render R/supplement.qmd first (quarto render R/supplement.qmd).")

candidates <- c(
  file.path(Sys.getenv("ProgramFiles(x86)"), "Microsoft/Edge/Application/msedge.exe"),
  file.path(Sys.getenv("ProgramFiles"), "Microsoft/Edge/Application/msedge.exe"),
  file.path(Sys.getenv("ProgramFiles"), "Google/Chrome/Application/chrome.exe"),
  file.path(Sys.getenv("ProgramFiles(x86)"), "Google/Chrome/Application/chrome.exe"),
  file.path(Sys.getenv("LOCALAPPDATA"), "Google/Chrome/Application/chrome.exe"),
  "/usr/bin/chromium", "/usr/bin/chromium-browser", "/usr/bin/google-chrome",
  "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome",
  "/Applications/Microsoft Edge.app/Contents/MacOS/Microsoft Edge")
browser <- candidates[file.exists(candidates)][1]
if (is.na(browser)) {
  stop("No Chromium browser (Microsoft Edge or Google Chrome) was found in the usual locations:\n  ",
       paste(candidates, collapse = "\n  "), "\nInstall one, or add its path to `candidates` in this script.")
}

work <- file.path(tempdir(), "supplement_pdf")
dir.create(work, showWarnings = FALSE)
profile <- file.path(work, "profile")
dir.create(profile, showWarnings = FALSE)
html_tmp <- file.path(work, "supplement.html")
pdf_tmp <- file.path(work, "supplement.pdf")
stopifnot(file.copy(html_file, html_tmp, overwrite = TRUE))
if (file.exists(pdf_tmp)) file.remove(pdf_tmp)

url <- paste0("file:///", sub("^/", "", gsub("\\\\", "/", normalizePath(html_tmp))))
args <- c("--headless", "--disable-gpu", "--no-first-run", "--no-default-browser-check", "--disable-extensions",
          paste0("--user-data-dir=", normalizePath(profile)), "--no-pdf-header-footer",
          "--virtual-time-budget=20000", "--run-all-compositor-stages-before-draw",
          paste0("--print-to-pdf=", normalizePath(pdf_tmp, mustWork = FALSE)), url)
cat("Printing with", basename(browser), "...\n")
status <- system2(browser, shQuote(args), stdout = TRUE, stderr = TRUE, timeout = 300)
if (!file.exists(pdf_tmp) || file.size(pdf_tmp) == 0) {
  stop("The browser did not write a PDF. Output of the browser:\n", paste(status, collapse = "\n"))
}
stopifnot(file.copy(pdf_tmp, pdf_file, overwrite = TRUE))
unlink(work, recursive = TRUE)
cat("Wrote", pdf_file, sprintf("(%.1f MB)", file.size(pdf_file) / 2^20), "\n")
