# Run from the Quarto project root after importing the ZIPs.
index_file <- "C:/Users/mduran29/Downloads/EPCL_Public_Safety_Report_Index.csv"
catalog_file <- "_epcl_archive/reports.csv"
if (!file.exists(index_file)) stop("Put EPCL_Public_Safety_Report_Index.csv in Downloads.")

read_catalog <- function(path) {
  read.csv(path, colClasses = "character", na.strings = NULL,
           fileEncoding = "UTF-8-BOM", check.names = FALSE)
}
key <- function(value) {
  value <- iconv(value, to = "ASCII//TRANSLIT", sub = "")
  gsub("[^a-z0-9]", "", tolower(value))
}

index <- read_catalog(index_file)
catalog <- read_catalog(catalog_file)
columns <- c("Agency or institution", "Report title", "PDF download URL",
             "Source or viewer URL", "Access status")
if (!all(columns %in% names(index))) stop("Unexpected columns in the original report index.")
index <- index[tolower(trimws(index[["Access status"]])) == "pdf verified" &
               grepl("^https?://", index[["PDF download URL"]], ignore.case = TRUE), ]
url_keys <- index[["PDF download URL"]]
filename_keys <- key(tools::file_path_sans_ext(
  basename(URLdecode(sub("[?#].*$", "", url_keys)))
))
agency_keys <- key(index[["Agency or institution"]])
title_keys <- key(index[["Report title"]])
linked <- 0L

for (i in which(!nzchar(trimws(catalog$pdf_url)))) {
  filename <- tools::file_path_sans_ext(basename(catalog$local_file[i]))
  filename <- sub("__[[:xdigit:]]{32}$", "", filename)
  keys <- unique(key(c(catalog$title[i], filename)))
  keys <- keys[nzchar(keys)]
  hits <- which(title_keys %in% keys | filename_keys %in% keys)
  if (length(unique(url_keys[hits])) > 1L) {
    hits <- hits[agency_keys[hits] == key(catalog$agency[i])]
  }
  if (length(unique(url_keys[hits])) != 1L) next
  hit <- hits[1L]
  catalog$pdf_url[i] <- url_keys[hit]
  source <- index[["Source or viewer URL"]][hit]
  if (!nzchar(catalog$source_url[i]) && grepl("^https?://", source, ignore.case = TRUE)) {
    catalog$source_url[i] <- source
  }
  linked <- linked + 1L
}

if (linked) {
  backup <- tempfile("reports-before-links-", tmpdir = "_epcl_archive", fileext = ".csv")
  if (!file.copy(catalog_file, backup)) stop("Could not back up the catalog.")
  write.csv(catalog, catalog_file, row.names = FALSE, fileEncoding = "UTF-8")
}
unmatched <- !nzchar(trimws(catalog$pdf_url))
write.csv(catalog[unmatched, c("report_id", "agency", "title", "local_file")],
          "_epcl_archive/unmatched-links.csv", row.names = FALSE, fileEncoding = "UTF-8")
message(linked, " linked automatically; ", sum(!unmatched), " ready to build; ",
        sum(unmatched), " without links (see _epcl_archive/unmatched-links.csv).")
