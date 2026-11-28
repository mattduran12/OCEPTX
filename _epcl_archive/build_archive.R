# Run from the Quarto project root. OCR is optional.
ocr <- "--ocr" %in% commandArgs(trailingOnly = TRUE)
packages <- c("pdftools", "jsonlite", "htmltools", if (ocr) "tesseract")
missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Install these R packages: ", paste(missing, collapse = ", "))

catalog <- read.csv("_epcl_archive/reports.csv", colClasses = "character",
                    na.strings = NULL, fileEncoding = "UTF-8")
required <- c("report_id", "title", "agency", "reporting_year", "pdf_url",
              "local_file", "document_type", "description", "keywords",
              "language", "date_added", "source_url")
if (!all(required %in% names(catalog))) stop("Missing catalog columns.")
catalog[required] <- lapply(catalog[required], trimws)
if (any(!nzchar(catalog$report_id)) || anyDuplicated(catalog$report_id)) {
  stop("Every report needs a unique, nonempty report_id.")
}
if (!nrow(catalog)) stop("The report catalog is empty.")
if (identical(Sys.getenv("EPCL_ARCHIVE_LINKS_ONLY"), "1")) {
  linked <- nzchar(catalog$pdf_url)
  message(sum(!linked), " reports without links will stay in the working catalog.")
  if (!any(linked)) stop("No reports have public PDF URLs. Review the link-matching output.")
  catalog <- catalog[linked, ]
}
reports <- catalog[, required]
if (any(!grepl("^[a-z0-9][a-z0-9_-]*$", reports$report_id))) {
  stop("Report IDs must contain lowercase letters, numbers, hyphens or underscores.")
}
host_local <- !nzchar(reports$pdf_url)
valid_url <- function(url) {
  grepl("^https?://[^/?#[:space:]]+[^[:cntrl:]\\\\ ]*$", url, ignore.case = TRUE)
}
invalid <- (!host_local & !valid_url(reports$pdf_url)) |
  (nzchar(reports$source_url) & !valid_url(reports$source_url)) |
  !nzchar(reports$title) | !nzchar(reports$agency)
if (any(invalid)) stop("Check titles, agencies and HTTP(S) links for: ",
                       paste(reports$report_id[invalid], collapse = ", "))

# Blank URLs use stable links to public copies alongside the archive.
if (any(host_local)) {
  sources <- reports$local_file[host_local]
  filenames <- paste0(reports$report_id[host_local], ".pdf")
  destinations <- file.path("archives/pdfs", filenames)
  sizes <- file.size(sources)
  if (any(is.na(sizes) | sizes <= 0 | dir.exists(sources))) {
    stop("Local PDFs are missing or empty: ",
         paste(sources[is.na(sizes) | sizes <= 0 | dir.exists(sources)], collapse = ", "))
  }
  if (any(sizes > 100 * 1024^2)) {
    stop("These PDFs exceed GitHub's per-file limit and need external hosting: ",
         paste(sources[sizes > 100 * 1024^2], collapse = ", "))
  }
  prior_copies <- list.files("archives/pdfs", full.names = TRUE)
  retained <- prior_copies[!basename(prior_copies) %in% filenames]
  if (sum(c(sizes, file.size(retained)), na.rm = TRUE) >= 1e9) {
    stop("The PDF collection alone reaches 1 GB. Use external PDF hosting.")
  }
  dir.create("archives/pdfs", recursive = TRUE, showWarnings = FALSE)
  changed <- !file.exists(destinations)
  present <- which(!changed)
  if (length(present)) {
    changed[present] <- tools::md5sum(sources[present]) !=
      tools::md5sum(destinations[present])
  }
  if (any(changed) &&
      !all(file.copy(sources[changed], destinations[changed], overwrite = TRUE))) {
    stop("Could not copy all PDFs to archives/pdfs.")
  }
  reports$pdf_url[host_local] <- paste0("pdfs/", filenames)
  message(sprintf("Public PDF copies: %.1f MB before the rest of the site.",
                  sum(c(sizes, file.size(retained)), na.rm = TRUE) / 1e6))
}

reports <- reports[order(tolower(reports$agency), -xtfrm(reports$reporting_year),
                         tolower(reports$title)), ]
dir.create("_epcl_archive/cache", showWarnings = FALSE)
page_count <- function(pages) nrow(pages)
index_report <- function(report) {
  path <- report$local_file
  if (!file.exists(path)) stop("Local PDF is missing")
  language <- if (tolower(report$language) %in% c("es", "spa", "spanish")) "spa" else "eng"
  cache <- file.path("_epcl_archive/cache", paste0(
    tools::md5sum(path), "-v1-", if (ocr) language else "text", ".rds"
  ))
  if (file.exists(cache)) return(readRDS(cache))

  pages <- pdftools::pdf_text(path)
  sparse <- nchar(gsub("[^[:alnum:]]", "", pages)) < 20L
  notes <- character()
  if (ocr && any(sparse)) {
    for (page in which(sparse)) {
      recognized <- tryCatch(
        pdftools::pdf_ocr_text(path, pages = page, dpi = 250, language = language),
        error = function(e) {
          notes <<- c(notes, paste0("page ", page, ": ", conditionMessage(e)))
          ""
        }
      )
      if (nzchar(trimws(recognized))) pages[page] <- recognized
    }
  }
  pages <- trimws(gsub("[[:space:]]+", " ", pages))
  keep <- nzchar(pages)
  sparse_after <- nchar(gsub("[^[:alnum:]]", "", pages)) < 20L
  result <- list(
    pages = data.frame(pdf_page = which(keep), text = pages[keep]),
    total = length(pages), sparse = sum(sparse_after), note = paste(notes, collapse = " | ")
  )
  if (!length(notes)) saveRDS(result, cache)
  result
}

page_lists <- vector("list", nrow(reports))
log_rows <- vector("list", nrow(reports))
for (i in seq_len(nrow(reports))) {
  report <- reports[i, ]
  message("[", i, "/", nrow(reports), "] ", report$title)
  result <- tryCatch(index_report(report), error = function(e) {
    list(pages = data.frame(pdf_page = integer(), text = character()),
         total = NA_integer_, sparse = NA_integer_, note = conditionMessage(e))
  })
  pages <- result$pages
  pages$report_id <- rep(report$report_id, nrow(pages))
  page_lists[[i]] <- pages
  log_rows[[i]] <- data.frame(report_id = report$report_id, title = report$title,
    total_pages = result$total, indexed_pages = page_count(pages),
    sparse_pages = result$sparse, note = result$note)
}

t <- htmltools::tags
agency_lists <- lapply(unique(reports$agency), function(agency) {
  group <- reports[reports$agency == agency, ]
  t$details(class = "epcl-agency",
    t$summary(paste0(agency, " (", nrow(group), ")")),
    t$ul(lapply(seq_len(nrow(group)), function(i) {
      report <- group[i, ]
      year <- if (nzchar(report$reporting_year)) paste0(" (", report$reporting_year, ")")
      source <- if (nzchar(report$source_url)) {
        htmltools::tagList(" · ", t$a(href = report$source_url, "Agency source"))
      }
      t$li(t$a(href = report$pdf_url, report$title), year, " · PDF", source)
    }))
  )
})
agency_html <- as.character(do.call(htmltools::tagList, agency_lists))
writeLines(enc2utf8(c(paste0(strrep("~", 4), "{=html}"), agency_html, strrep("~", 4))),
           "archives/_agency-list.qmd", useBytes = TRUE)
reports$local_file <- NULL
jsonlite::write_json(list(reports = reports, pages = do.call(rbind, page_lists)),
                     "archives/search-index.json", dataframe = "rows", auto_unbox = TRUE)
write.csv(do.call(rbind, log_rows), "_epcl_archive/index-log.csv",
          row.names = FALSE, fileEncoding = "UTF-8")
message(sprintf("Published index: %.1f MB before compression",
                file.size("archives/search-index.json") / 1e6))
