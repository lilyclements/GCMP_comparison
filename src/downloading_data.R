library(rvest)
library(httr)


# Getting TAMSAT data -----------------------------------------------------------------
base_url  <- "https://gws-access.jasmin.ac.uk/public/tamsat/rfe/data/v3.2/daily/"
dest_dir  <- "C:/Users/lclem/Downloads/TAMSAT_daily"
dir.create(dest_dir, showWarnings = FALSE, recursive = TRUE)

years  <- 2000:2021
months <- sprintf("%02d", 1:12)  # "01", "02", ..., "12"

for (yr in years) {
  for (mo in months) {
    
    folder_url <- paste0(base_url, yr, "/", mo, "/")
    cat("Scanning:", folder_url, "\n")
    
    # Get list of .nc files in this folder
    nc_files <- tryCatch({
      page  <- read_html(folder_url)
      links <- page |> html_elements("a") |> html_attr("href")
      links[grepl("\\.nc$", links)]
    }, error = function(e) {
      message("  Could not read folder: ", folder_url)
      character(0)
    })
    
    if (length(nc_files) == 0) {
      cat("  No .nc files found, skipping\n")
      next
    }
    
    # Make absolute URLs if needed
    nc_urls <- ifelse(
      startsWith(nc_files, "http"),
      nc_files,
      paste0(folder_url, nc_files)
    )
    
    # Download each file
    for (url in nc_urls) {
      fname <- basename(url)
      dest  <- file.path(dest_dir, fname)
      
      if (file.exists(dest)) {
        cat("  Already exists, skipping:", fname, "\n")
        next
      }
      
      cat("  Downloading:", fname, "\n")
      tryCatch(
        download.file(url, destfile = dest, mode = "wb", quiet = TRUE),
        error = function(e) message("  ERROR: ", e$message)
      )
    }
  }
}

cat("Done! Files saved to:", dest_dir, "\n")


# Getting RFE data --------------------------------------------------------------------
base_url  <- "https://gws-access.jasmin.ac.uk/public/tamsat/tamsat_alert/non_TAMSAT/RFE/v2.0/daily/nominal/"
dest_dir  <- "C:/Users/lclem/Downloads/RFE_daily"
dir.create(dest_dir, showWarnings = FALSE, recursive = TRUE)

years  <- 2001:2019
months <- sprintf("%02d", 1:12)  # "01", "02", ..., "12"

for (yr in years) {
  for (mo in months) {
    
    folder_url <- paste0(base_url, yr, "/", mo, "/")
    cat("Scanning:", folder_url, "\n")
    
    # Get list of .nc files in this folder
    nc_files <- tryCatch({
      page  <- read_html(folder_url)
      links <- page |> html_elements("a") |> html_attr("href")
      links[grepl("\\.nc$", links)]
    }, error = function(e) {
      message("  Could not read folder: ", folder_url)
      character(0)
    })
    
    if (length(nc_files) == 0) {
      cat("  No .nc files found, skipping\n")
      next
    }
    
    # Make absolute URLs if needed
    nc_urls <- ifelse(
      startsWith(nc_files, "http"),
      nc_files,
      paste0(folder_url, nc_files)
    )
    
    # Download each file
    for (url in nc_urls) {
      fname <- basename(url)
      dest  <- file.path(dest_dir, fname)
      
      if (file.exists(dest)) {
        cat("  Already exists, skipping:", fname, "\n")
        next
      }
      
      cat("  Downloading:", fname, "\n")
      tryCatch(
        download.file(url, destfile = dest, mode = "wb", quiet = TRUE),
        error = function(e) message("  ERROR: ", e$message)
      )
    }
  }
}

cat("Done! Files saved to:", dest_dir, "\n")


# Getting IMERG data ----------------------------------------------------------------
base_url <- "https://gws-access.jasmin.ac.uk/public/tamsat/tamsat_alert/non_TAMSAT/GPM-IMERG/late/V07/daily/"

# --- 1. Scrape all .nc file links ---
page   <- read_html(base_url)
links  <- page |> html_elements("a") |> html_attr("href")
nc_files <- links[grepl("\\.nc$", links)]

# If links are relative, make them absolute
nc_urls <- ifelse(
  startsWith(nc_files, "http"),
  nc_files,
  paste0(base_url, nc_files)
)

cat("Found", length(nc_urls), ".nc files\n")

# --- 2. Set destination folder ---
dest_dir <- "C:/Users/lclem/Downloads/GPM_IMERG_daily"
dir.create(dest_dir, showWarnings = FALSE, recursive = TRUE)

# --- 3. Download all files ---
for (url in nc_urls) {
  fname <- basename(url)
  dest  <- file.path(dest_dir, fname)
  
  if (file.exists(dest)) {
    cat("Already exists, skipping:", fname, "\n")
    next
  }
  
  cat("Downloading:", fname, "\n")
  result <- tryCatch(
    download.file(url, destfile = dest, mode = "wb", quiet = TRUE),
    error = function(e) { message("  ERROR: ", e$message); NA }
  )
}

cat("Done! Files saved to:", dest_dir, "\n")
