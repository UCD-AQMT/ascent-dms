# Upload monthly L1a files to gdex

#library(ascentr)
library(dplyr)
local_path <- "c:/Users/sraffuse/OneDrive - University of California, Davis/Documents/ASCENT/DataExport/2023-2024_delivery/"

upload_file <- function(file, gdex_path) {
  filename <- fs::path_file(file)
  gdex_name <- fs::path_join(c(gdex_path, filename))
  gdex_upload(file, gdex_name)
}

# Xact L2
xact_path <- fs::path_join(c(local_path, "Xact", "L2"))
xact <- fs::dir_ls(xact_path, glob = "*.zip")
gdex_path <- "Xact/L2"
res <- purrr::map(xact, upload_file, .progress = TRUE)

# AE33 L2 files
ae33_path <- fs::path_join(c(local_path, "AE33", "L2"))
ae33 <- fs::dir_ls(ae33_path, glob = "*.zip")
gdex_path <- "AE33/L2"
res <- purrr::map(ae33, upload_file, .progress = TRUE)

# ACSM L2 files
acsm_path <- fs::path_join(c(local_path, "ACSM", "L2"))
acsm <- fs::dir_ls(acsm_path, glob = "*.zip")
gdex_path <- "ACSM/L2"
res <- purrr::map(acsm, upload_file, .progress = TRUE)

# SMPS L2 files
smps_path <- fs::path_join(c(local_path, "SMPS", "L2"))
smps <- fs::dir_ls(smps_path, glob = "*.zip")
gdex_path <- "SMPS/L2"
res <- purrr::map(smps, upload_file, .progress = TRUE)

# Stragglers
ae33_LA <- fs::dir_ls(ae33_path, regexp = "LosAngeles")
gdex_path <- "AE33/L2"
res <- purrr::map(ae33_LA, upload_file, .progress = TRUE)

ae33_LR <- fs::dir_ls(ae33_path, regexp = "LookRock")
res <- purrr::map(ae33_LR, upload_file, .progress = TRUE)

xact_others <- fs::dir_ls(xact_path, regexp = "LosAngeles|Rubidoux|LaCasa|LookRock")
gdex_path <- "Xact/L2"
res <- purrr::map(xact_others, upload_file, .progress = TRUE)

acsm_others <- fs::dir_ls(acsm_path, regexp = "LosAngeles|LaCasa")
gdex_path <- "ACSM/L2"
res <- purrr::map(acsm_others, upload_file, .progress = TRUE)

### L1b data 2023 - May 2026
l1b_path <- "C:/Users/sraffuse/OneDrive - University of California, Davis/Documents/ASCENT/DataExport/L1_monthly/"
ae33 <- fs::dir_ls(l1b_path, regexp = "AE33")
gdex_path <- "AE33/L1"
res <- purrr::map(ae33, upload_file, .progress = TRUE)

acsm <- fs::dir_ls(l1b_path, regexp = "ACSM")
gdex_path <- "ACSM/L1"
res <- purrr::map(acsm, upload_file, .progress = TRUE)

smps <- fs::dir_ls(l1b_path, regexp = "SMPS")
gdex_path <- "SMPS/L1"
res <- purrr::map(smps, upload_file, .progress = TRUE)

xact <- fs::dir_ls(l1b_path, regexp = "Xact")
gdex_path <- "Xact/L1"
res <- purrr::map(xact, upload_file, .progress = TRUE)

### NOTE: added gdex_path to upload file after this


## Need to upload June 2026
upload_instrument <- function(instrument, month) {
  
  reg <- paste0(instrument, "\\w+", month)
  files <- fs::dir_ls(l1b_path, regexp = reg)
  gdex_path <- paste0(instrument, "/L1")
  res <- purrr::map(files, \(x) upload_file(x, gdex_path), .progress = TRUE)
}
r <- upload_instrument("Xact", "202606")
r <- upload_instrument("ACSM", "202606")
r <- upload_instrument("SMPS", "202606")
r <- upload_instrument("AE33", "202606")

# Some stragglers
acsm_houston <- fs::dir_ls(acsm_path, regexp = "Houston")
gdex_path <- "ACSM/L2"
res <- purrr::map(acsm_houston, \(x) upload_file(x, gdex_path), .progress = TRUE)

smps_l2 <- fs::dir_ls(smps_path, regexp = "Lawrenceville")
gdex_path <- "SMPS/L2"
res <- purrr::map(smps_l2, \(x) upload_file(x, gdex_path), .progress = TRUE)

smps_l1 <- fs::dir_ls(local_path <- "c:/Users/sraffuse/OneDrive - University of California, Davis/Documents/ASCENT/DataExport/2023-2024_delivery/SMPS/L1b",
                      regexp = "Lawrenceville")
gdex_path <- "SMPS/L1"
res <- purrr::map(smps_l1, \(x) upload_file(x, gdex_path), .progress = TRUE)

# Replaced LosAngeles SMPS L2
smps_path <- fs::path_join(c(local_path, "SMPS", "L2"))
smps_l2 <- fs::dir_ls(smps_path, regexp = "LosAngeles")
gdex_path <- "SMPS/L2"
res <- purrr::map(smps_l2, \(x) upload_file(x, gdex_path), .progress = TRUE)

# Replace CheekaPeak ACSM L2
f <- gdex_ls_path("ACSM/L2")
delete_me <- grep("CheekaPeak", f, value = TRUE)
purrr::walk(delete_me, gdex_delete)
acsm_path <- fs::path_join(c(local_path, "ACSM", "L2"))
acsm_cpo <- fs::dir_ls(acsm_path, regexp = "CheekaPeak")
gdex_path <- "ACSM/L2"
res <- purrr::map(acsm_cpo, \(x) upload_file(x, gdex_path), .progress = TRUE)

# Replace DeltaJunction SMPS L2
f <- gdex_ls_path("SMPS/L2")
delete_me <- grep("DeltaJunction", f, value = TRUE)
purrr::walk(delete_me, gdex_delete)
smps_path <- fs::path_join(c(local_path, "SMPS", "L2"))
smps_l2 <- fs::dir_ls(smps_path, regexp = "DeltaJunction")
gdex_path <- "SMPS/L2"
res <- purrr::map(smps_l2, \(x) upload_file(x, gdex_path), .progress = TRUE)

# Replace all ACSM L2 (typo in old version)
f <- gdex_ls_path("ACSM/L2")
purrr::walk(f, gdex_delete)
acsm_path <- fs::path_join(c(local_path, "ACSM", "L2"))
acsm <- fs::dir_ls(acsm_path, glob = "*.zip")
gdex_path <- "ACSM/L2"
res <- purrr::map(acsm, \(x) upload_file(x, gdex_path), .progress = TRUE)

# Replace LaCasa SMPS L2
f <- gdex_ls_path("SMPS/L2")
delete_me <- grep("LaCasa", f, value = TRUE)
purrr::walk(delete_me, gdex_delete)
smps_path <- fs::path_join(c(local_path, "SMPS", "L2"))
smps_l2 <- fs::dir_ls(smps_path, regexp = "LaCasa")
gdex_path <- "SMPS/L2"
res <- purrr::map(smps_l2, \(x) upload_file(x, gdex_path), .progress = TRUE)

# Replace QueensCollege SMPS L2
f <- gdex_ls_path("SMPS/L2")
delete_me <- grep("QueensCollege", f, value = TRUE)
purrr::walk(delete_me, gdex_delete)
smps_path <- fs::path_join(c(local_path, "SMPS", "L2"))
smps_l2 <- fs::dir_ls(smps_path, regexp = "QueensCollege")
gdex_path <- "SMPS/L2"
res <- purrr::map(smps_l2, \(x) upload_file(x, gdex_path), .progress = TRUE)

# Replace Yellowstone SMPS L2
f <- gdex_ls_path("SMPS/L2")
delete_me <- grep("Yellowstone", f, value = TRUE)
purrr::walk(delete_me, gdex_delete)
smps_path <- fs::path_join(c(local_path, "SMPS", "L2"))
smps_l2 <- fs::dir_ls(smps_path, regexp = "Yellowstone")
gdex_path <- "SMPS/L2"
res <- purrr::map(smps_l2, \(x) upload_file(x, gdex_path), .progress = TRUE)

# Add LookRock SMPS L2
smps_path <- fs::path_join(c(local_path, "SMPS", "L2"))
smps_l2 <- fs::dir_ls(smps_path, regexp = "LookRock")
gdex_path <- "SMPS/L2"
res <- purrr::map(smps_l2, \(x) upload_file(x, gdex_path), .progress = TRUE)  


# Upload L2N data
# ACSM
local_path <- "c:/Users/sraffuse/OneDrive - University of California, Davis/Documents/ASCENT/DataExport/2023-2024_delivery/"
acsm_l2n_path <- fs::path_join(c(local_path, "ACSM", "L2N"))
acsm_l2n <- fs::dir_ls(acsm_l2n_path, glob = "*.zip")
gdex_path <- "ACSM/L2N"
res <- purrr::map(acsm_l2n, \(x) upload_file(x, gdex_path), .progress = TRUE)

# AE33
ae33_l2n_path <- fs::path_join(c(local_path, "AE33", "L2N"))
ae33_l2n <- fs::dir_ls(ae33_l2n_path, glob = "*.zip")
gdex_path <- "AE33/L2N"
res <- purrr::map(ae33_l2n, \(x) upload_file(x, gdex_path), .progress = TRUE)

# SMPS
smps_l2n_path <- fs::path_join(c(local_path, "SMPS", "L2N"))
smps_l2n <- fs::dir_ls(smps_l2n_path, glob = "*.zip")
gdex_path <- "SMPS/L2N"
res <- purrr::map(smps_l2n, \(x) upload_file(x, gdex_path), .progress = TRUE)


#### Updated data based on early adopter feedback 10/19/26
# SMPS L1
smps_l1_path <- fs::path_join(c(local_path, "SMPS", "L1b"))
smps_l1 <- fs::dir_ls(smps_l1_path, glob = "*.zip")
gdex_path <- "SMPS/L1"
res <- purrr::map(smps_l1, \(x) upload_file(x, gdex_path), .progress = TRUE)





