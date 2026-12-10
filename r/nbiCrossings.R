# nbiCrossings.R
# One-time prep, used instead of fetchCrossings.R while the OpenStreetMap
# (Overpass) servers refuse requests. Finds real bridge locations over the
# barrier rivers from the US National Bridge Inventory (NBI), adds Natural Earth
# ferry routes, and writes frodoOutputs/crossings/osmCrossings.csv, which
# loadCrossings() in modelParams.R picks up automatically.
#
# Coverage: the NBI is US-only. Canadian and Mexican rivers (Fraser, Ottawa,
# Nelson, Peace, Liard, La Grande, Churchill, Usumacinta, the Canadian side of
# the St. Lawrence...) keep their hand-listed bridges: loadCrossings() keeps any
# hand-listed bridge with no crossing in this file within handKeepKm.
#
# Before running:
#   1. Go to https://www.fhwa.dot.gov/bridge/nbi/ascii2025.cfm
#   2. Under "Delimited Files", download "Highway Bridges for all States (in a
#      single file)" and unzip it.
#   3. Set nbiPath below to the unzipped .txt file.
# Data: FHWA National Bridge Inventory, 2025 (public domain).

library(terra)
library(sf)
library(rnaturalearth)
sf_use_s2(FALSE)
source(Find(file.exists, c("modelParams.R", file.path("r", "modelParams.R"))))

nbiPath <- "C:\\Users\\ajdur\\Downloads\\2025HwyBridgesDelimitedAllStates.txt"  # set to your unzipped file
nbiMinLengthM <- 60   # canyon rivers are narrow (Manning Crevice spans 91 m); the
                      # name and distance checks below do the real filtering
nbiMatchKm <- 3       # a bridge must lie this close to its river's (Natural Earth) line

if (!file.exists(nbiPath)) stop("Set nbiPath to the unzipped NBI file first (see the top of this script).")
dir.create(dirname(crossingsPath), recursive = TRUE, showWarnings = FALSE)

# What the NBI calls each river in "features intersected" (item 6A, free text,
# often abbreviated). Each pattern is checked only against bridges near that river.
nbiNames <- c(
  "Mississippi" = "MISSISS|MISS\\.? ?R(IV|\\b)", "Missouri" = "MISSOURI|MO\\.? ?RIV",
  "Ohio" = "OHIO", "St. Lawrence" = "LAWRENCE", "Columbia" = "COLUMBIA",
  "Atchafalaya" = "ATCHAF", "Niagara" = "NIAGARA", "Detroit" = "DETROIT",
  "St. Clair" = "CLAIR", "Tennessee" = "TENN", "Red" = "RED R", "Snake" = "SNAKE",
  "Mobile" = "MOBILE|TENSAW", "Colorado" = "COLORADO", "Salmon" = "SALMON"
)

# ---- Read the NBI ------------------------------------------------------------------
message("Reading the NBI (about 620,000 bridges)...")
nbi <- read.csv(nbiPath, quote = "'", colClasses = "character", check.names = FALSE)
need <- c("STRUCTURE_NUMBER_008", "FACILITY_CARRIED_007", "FEATURES_DESC_006A",
          "LAT_016", "LONG_017", "STRUCTURE_LEN_MT_049", "SERVICE_UND_042B")
if (!all(need %in% names(nbi))) stop("Unexpected NBI columns; missing: ", paste(setdiff(need, names(nbi)), collapse = ", "))

# Item 16 latitude is DDMMSSss; item 17 longitude is DDDMMSSss, west positive
dms <- function(x, degDigits) {
  x <- formatC(as.numeric(x), width = degDigits + 6, flag = "0", format = "d")
  as.numeric(substr(x, 1, degDigits)) + as.numeric(substr(x, degDigits + 1, degDigits + 2)) / 60 +
    as.numeric(substr(x, degDigits + 3, degDigits + 6)) / 360000
}
nbi$lat <- dms(nbi$LAT_016, 2)
nbi$lon <- -dms(nbi$LONG_017, 3)
nbi$lengthM <- as.numeric(nbi$STRUCTURE_LEN_MT_049)
feature <- toupper(nbi$FEATURES_DESC_006A)
# Over a waterway (042B codes 5-9), long enough, with usable coordinates
keep <- nbi$SERVICE_UND_042B %in% as.character(5:9) & nbi$lengthM >= nbiMinLengthM &
  is.finite(nbi$lat) & is.finite(nbi$lon) & nbi$lat > 15 & nbi$lon < -60
nbi <- nbi[keep, ]; feature <- feature[keep]
message(sum(keep), " bridges over water at least ", nbiMinLengthM, " m long")

# ---- Match to the barrier rivers ----------------------------------------------------
rivers <- loadBarrierRivers()
riversSf <- st_transform(st_as_sf(rivers), crossingCrs)
pts <- st_transform(st_as_sf(nbi, coords = c("lon", "lat"), crs = 4326, remove = FALSE), crossingCrs)
found <- list()
for (r in intersect(names(nbiNames), unique(riversSf$river))) {
  u <- st_union(riversSf[riversSf$river == r, ])
  near <- which(lengths(st_is_within_distance(pts, u, nbiMatchKm * 1000)) > 0)
  near <- near[grepl(nbiNames[[r]], feature[near])]
  if (!length(near)) next
  onRiver <- st_cast(st_nearest_points(pts[near, ], u), "POINT")[c(FALSE, TRUE)]
  ll <- st_coordinates(st_transform(onRiver, 4326))
  found[[r]] <- data.frame(name = trimws(nbi$FACILITY_CARRIED_007[near]), river = r,
                           lon = ll[, 1], lat = ll[, 2], type = "bridge",
                           lengthM = round(nbi$lengthM[near]), osmId = paste0("nbi/", trimws(nbi$STRUCTURE_NUMBER_008[near])))
}
if (!length(found)) stop("No NBI bridges matched any barrier river; check nbiPath and the column names.")
bridgesNbi <- mergeCrossings(do.call(rbind, unname(found)))
bridgesNbi$source <- "National Bridge Inventory"

# ---- Ferries from Natural Earth -------------------------------------------------------
roads <- ne_download(scale = 10, type = "roads", category = "cultural", returnclass = "sf")
ferries <- roads[grepl("ferry", roads$type, ignore.case = TRUE), ]
ferries$name <- if ("name" %in% names(ferries)) ferries$name else NA
ferries$osmId <- NA_character_
ferries <- suppressWarnings(st_cast(st_cast(ferries[, c("name", "osmId")], "MULTILINESTRING"), "LINESTRING"))
ferriesFound <- mergeCrossings(findRiverCrossings(ferries, rivers, "ferry"))
ferriesFound$source <- rep("Natural Earth", nrow(ferriesFound))

crossings <- rbind(bridgesNbi[, c("name", "river", "lon", "lat", "type", "lengthM", "osmId", "source")],
                   if (nrow(ferriesFound)) ferriesFound[, c("name", "river", "lon", "lat", "type", "lengthM", "osmId", "source")])
write.csv(crossings, crossingsPath, row.names = FALSE)
st_write(st_as_sf(crossings, coords = c("lon", "lat"), crs = 4326),
         sub("\\.csv$", ".geojson", crossingsPath), delete_dsn = TRUE, quiet = TRUE)

# ---- Summary: NBI crossings next to the hand list ----------------------------------
rivs <- sort(unique(c(crossings$river, bridges$river)))
summary <- data.frame(river = rivs,
  nbiBridges = vapply(rivs, function(r) sum(crossings$river == r & crossings$type == "bridge"), 0),
  ferries = vapply(rivs, function(r) sum(crossings$river == r & crossings$type == "ferry"), 0),
  handList = vapply(rivs, function(r) sum(bridges$river == r), 0))
print(summary, row.names = FALSE)
cat(sprintf("Wrote %d crossings to %s. Rivers with no NBI bridges keep their hand-listed ones.\n",
            nrow(crossings), crossingsPath))
cat("Open osmCrossings.geojson in QGIS to check the bridges sit on the right rivers.\n")
