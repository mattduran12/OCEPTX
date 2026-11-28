# Run from the Quarto project root.
downloads <- "C:/Users/mduran29/Downloads"
destination <- "_epcl_archive/pdfs"
catalog_path <- "_epcl_archive/reports.csv"
manifest_path <- "_epcl_archive/import-log.csv"

archives <- file.path(downloads, sprintf("EPCL_Reports_%02d_of_12.zip", 1:12))
missing <- archives[!file.exists(archives)]
if (length(missing)) stop("Missing ZIP files:\n", paste(missing, collapse = "\n"))

dir.create(destination, recursive = TRUE, showWarnings = FALSE)
manifest <- list()

for (archive in archives) {
  message("Importing ", basename(archive))
  entries <- utils::unzip(archive, list = TRUE)$Name
  pdfs <- entries[grepl("\\.pdf$", entries, ignore.case = TRUE)]
  if (anyDuplicated(pdfs)) stop("Duplicate entry names in ", basename(archive))

  for (entry in pdfs) {
    parts <- strsplit(entry, "/", fixed = TRUE)[[1]]
    if (startsWith(entry, "/") || any(parts %in% c("", ".", "..")) ||
        any(grepl('[<>:"|?*]', parts)) || grepl("\\", entry, fixed = TRUE)) {
      stop("Unsafe or unsupported ZIP entry: ", entry)
    }
    while (length(parts) > 1L &&
           grepl("^EPCL[ _-]Reports($|[ _-])", parts[1], ignore.case = TRUE)) {
      parts <- parts[-1]
    }
    if (length(parts) == 1L) parts <- c("Unassigned", parts)
    folder <- do.call(file.path, as.list(c(destination, head(parts, -1))))
    dir.create(folder, recursive = TRUE, showWarnings = FALSE)
    stage <- tempfile()
    dir.create(stage)
    outcome <- tryCatch({
      utils::unzip(archive, files = entry, exdir = stage, junkpaths = TRUE)
      extracted <- file.path(stage, tail(parts, 1))
      if (!file.exists(extracted)) stop("Could not extract ", entry)
      if (!identical(readBin(extracted, "raw", 5L), charToRaw("%PDF-"))) {
        stop("File does not start with a PDF header: ", entry)
      }
      target <- file.path(folder, basename(extracted))
      hash <- unname(tools::md5sum(extracted))
      if (file.exists(target) && unname(tools::md5sum(target)) != hash) {
        stem <- tools::file_path_sans_ext(basename(extracted))
        target <- file.path(folder, paste0(stem, "__", hash, ".pdf"))
      }
      status <- "Imported"
      if (file.exists(target)) {
        if (unname(tools::md5sum(target)) != hash) stop("Name collision: ", target)
        status <- "Already present"
      } else if (!file.copy(extracted, target)) {
        stop("Could not copy ", target)
      }
      data.frame(zip = basename(archive), entry = entry, local_file = target,
                 status = status, stringsAsFactors = FALSE)
    }, finally = unlink(stage, recursive = TRUE))
    manifest[[length(manifest) + 1L]] <- outcome
  }
}

if (!length(manifest)) stop("No PDF files found in the ZIPs.")
write.csv(do.call(rbind, manifest), manifest_path, row.names = FALSE, fileEncoding = "UTF-8")
paths <- list.files(destination, "\\.pdf$", recursive = TRUE, ignore.case = TRUE)
existing <- if (file.exists(catalog_path)) {
  read.csv(catalog_path, colClasses = "character", na.strings = NULL,
           fileEncoding = "UTF-8", check.names = FALSE)
}
new_paths <- paths[!file.path(destination, paths) %in% existing$local_file]
if (length(new_paths)) {
  stem <- tools::file_path_sans_ext(basename(new_paths))
  title <- gsub("_+", " ", sub("__[[:xdigit:]]{32}$", "", stem))
  year_match <- regexpr("(?<![0-9])(?:19|20)[0-9]{2}(?![0-9])", title, perl = TRUE)
  year <- ifelse(year_match > 0L, substr(title, year_match, year_match + 3L), "")
  first_id <- nrow(existing)
  if (is.null(first_id)) first_id <- 0L
  ids <- make.unique(c(existing$report_id, sprintf("epcl-%05d", first_id + seq_along(new_paths))))
  additions <- data.frame(
    report_id = tail(ids, length(new_paths)),
    local_file = file.path(destination, new_paths),
    title = title, agency = sub("/.*", "", new_paths), reporting_year = year,
    document_type = "", description = "", keywords = "", language = "",
    date_added = as.character(Sys.Date()), pdf_url = "", source_url = "",
    stringsAsFactors = FALSE
  )
  if (!is.null(existing)) {
    for (field in setdiff(names(existing), names(additions))) additions[[field]] <- ""
    for (field in setdiff(names(additions), names(existing))) existing[[field]] <- ""
  }
  write.csv(rbind(existing, additions), catalog_path, row.names = FALSE, fileEncoding = "UTF-8")
}
message(length(paths), " PDFs in ", destination, ". Review ", catalog_path,
        " before building the archive. Blank PDF URLs use public copies.")
