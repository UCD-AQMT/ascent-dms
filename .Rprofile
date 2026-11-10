# Use system tar to handle GitHub archive PAX headers (shinyapps.io build fix)
if (nzchar(Sys.which("tar"))) Sys.setenv(TAR = Sys.which("tar"))

# Pin to a dated Posit Package Manager snapshot (not /latest) so that
# package versions captured in renv.lock stay resolvable on shinyapps.io's
# build servers, which fetch exact pinned versions at deploy time.
options(repos = c(CRAN = "https://packagemanager.posit.co/cran/2026-10-10"))

# Set up renv
Sys.setenv(
  RENV_PATHS_RENV = file.path("./services/r/renv/"),
  RENV_PATHS_LOCKFILE = file.path("./services/r/renv.lock")
)

source("./services/r/renv/activate.R")
