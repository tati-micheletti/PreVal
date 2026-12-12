# Birds, step 1 (REUSE of birdMonitor): route-year tables of Reviere (territory counts) with the 1 km landscape covariates.
# Calls birdMonitor's own occurrencePrepGerLandscape() READ-ONLY (its R files are sourced, never modified) for the two planned
# species, with spatial thinning OFF, and writes into PreVal_refit/data_birds/territories (git-ignored).
#   Rscript birds/prepare_route_year_tables.R
.libPaths(c(file.path(Sys.getenv("LOCALAPPDATA"), "R", "win-library", "4.6"), .libPaths()))
suppressMessages({library(sf); library(terra); library(dplyr); library(tidyr); library(readxl)})
bm <- "C:/Users/michelet/Documents/GitHub/birdMonitor"
# the module's R/ folder only defines functions: source them all (read-only)
for (p in list.files(file.path(bm, "modules/dataPrep_Monitor/R"), pattern = "[.]R$", full.names = TRUE)) source(p)
if (exists("warmUpSfProj")) warmUpSfProj()
out <- "data_birds"; dir.create(file.path(out, "cache"), recursive = TRUE, showWarnings = FALSE)
sp <- c("Chloris chloris", "Dendrocopos major")
if (nzchar(Sys.getenv("PREVAL_PREP_SPECIES"))) sp <- strsplit(Sys.getenv("PREVAL_PREP_SPECIES"), ",")[[1]]   # ADDED 2026-12-09: other species by environment variable (e.g. "Picus viridis"); default unchanged
res <- occurrencePrepGerLandscape(
  ddaTerritoriesXlsxPath = file.path(bm, "inputs/response/raw/territories/BirdStats_Daten2005-2024D_alle.xlsx"),
  ddaVisitsXlsxPath = file.path(bm, "inputs/response/raw/territories/BirdStats_Visits2005-2024D.xlsx"),
  probeflaechenShpPath = file.path(bm, "inputs/response/raw/MhB/MhB_Probeflaechen_DE_S2637_epsg25832.shp"),
  processedRoot = file.path(bm, "inputs/predictors/processed"), outputDir = file.path(out, "territories"),
  species = sp, landscapeYears = setNames(rep(list(2005:2024), length(sp)), sp), resolutionConfig = NULL, sharedResolutionM = 1000,   # CHANGED 2026-12-09: landscapeYears has one entry per species (was list(2005:2024, 2005:2024))
  localeCtype = Sys.getlocale("LC_CTYPE"), useThinning = FALSE, perSpeciesDataSource = NULL,
  germanNames = c("Chloris chloris" = "Gr\u00fcnfink", "Dendrocopos major" = "Buntspecht", "Picus viridis" = "Grünspecht"), cachePath = file.path(out, "cache"))   # ADDED 2026-12-09: "Picus viridis" (Gruenspecht, EURING 8560)
print(basename(res)[1:6]); cat("files:", length(res), "\n")
