# fetchCrossings.R
# One-time prep: find every real bridge and ferry over the barrier rivers in
# OpenStreetMap, so river gaps open where people can actually cross instead of at
# hand-placed city points. Writes frodoOutputs/crossings/osmCrossings.csv, which
# loadCrossings() in modelParams.R picks up automatically on the next run.
#
# How it works:
#   1. Walk along every barrier river and list the 1-degree tiles it passes through.
#   2. Ask the Overpass API, tile by tile, for bridges carrying a road or path and
#      for ferry routes, at least minCrossingLengthM long. Each tile is cached, so
#      rerunning after a failure only fetches what's missing.
#   3. Keep only ways that actually cross a barrier river (findRiverCrossings),
#      and merge twin spans and close neighbors (mergeCrossings).
# Hand-listed bridges with no OSM crossing nearby are still used (mostly roads
# over dams, which OSM rarely tags as bridges); the main scripts report them.
#
# Data (c) OpenStreetMap contributors, ODbL. Credit OSM in the methods text.

library(terra)
library(sf)
library(rnaturalearth)
if (!requireNamespace("jsonlite", quietly = TRUE)) install.packages("jsonlite")
sf_use_s2(FALSE)
source(Find(file.exists, c("modelParams.R", file.path("r", "modelParams.R"))))

tileDeg <- 1        # tile size in degrees
tilePadDeg <- 0.05  # overlap, so bridges on a tile edge are never missed
tileDir <- file.path(dirname(crossingsPath), "osmTiles")
dir.create(tileDir, recursive = TRUE, showWarnings = FALSE)
mirrors <- c("https://overpass-api.de/api/interpreter",
             "https://overpass.kumi.systems/api/interpreter",
             "https://overpass.private.coffee/api/interpreter",
             "https://maps.mail.ru/osm/tools/overpass/api/interpreter")
# Windows has two ways to download; which one works depends on the network
# (wininet worked for the DEM tiles). The server check below tries both.
downloadMethods <- if (.Platform$OS.type == "windows") c("libcurl", "wininet") else "libcurl"
skipHighway <- c("proposed", "construction", "abandoned", "disused", "razed", "platform")

# ---- 1. Tiles along the rivers -------------------------------------------------
rivers <- loadBarrierRivers()
riverLines <- suppressWarnings(st_cast(st_cast(st_transform(st_as_sf(rivers), crossingCrs),
                                               "MULTILINESTRING"), "LINESTRING"))
samples <- st_coordinates(st_transform(st_line_sample(riverLines, density = 1 / 2000), 4326))
tiles <- unique(data.frame(w = floor(samples[, "X"] / tileDeg) * tileDeg,
                           s = floor(samples[, "Y"] / tileDeg) * tileDeg))
tiles$file <- file.path(tileDir, sprintf("tile_%g_%g.json", tiles$w, tiles$s))
message(nrow(tiles), " tiles along the barrier rivers; ", sum(file.exists(tiles$file)), " already cached")

# ---- 2. Overpass, one tile at a time -------------------------------------------
overpassQuery <- function(w, s) {
  bb <- sprintf("%.3f,%.3f,%.3f,%.3f", s - tilePadDeg, w - tilePadDeg,
                s + tileDeg + tilePadDeg, w + tileDeg + tilePadDeg)
  minLen <- minCrossingLengthM
  paste0('[out:json][timeout:300];(',
         'way["highway"]["bridge"]["bridge"!="no"](', bb, ')(if: length() > ', minLen, ');',
         'way["route"="ferry"](', bb, ')(if: length() > ', minLen, ');',
         ');out tags geom;')
}
readTile <- function(path) {
  j <- tryCatch(jsonlite::fromJSON(path, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(j) || is.null(j$elements)) return(NULL)
  if (!is.null(j$remark) && grepl("error", j$remark, ignore.case = TRUE)) return(NULL)  # timed out partway
  j
}

# R gives up on any download after 60 s by default, but a busy Overpass server can
# take minutes to answer, so allow the full server timeout plus a margin.
options(timeout = 420)
# overpass-api.de now answers "406 Not Acceptable" to clients that don't say who
# they are, and bans clients that keep hitting 406 or 429. So identify the script
# (descriptive User-Agent and Referer, broad Accept), and stop using a server for
# the rest of the run as soon as it refuses us.
projectUrl <- "https://github.com/ajdur96/Distance-to-Mt-Doom"
options(HTTPUserAgent = paste0("DistanceToMtDoom/1.0 (+", projectUrl, "; R fetchCrossings.R)"))
requestHeaders <- c(Referer = projectUrl, Accept = "*/*")
logFile <- file.path(dirname(crossingsPath), "fetchLog.txt")
logLine <- function(...) cat(format(Sys.time(), "%H:%M:%S "), sprintf(...), "\n", sep = "", file = logFile, append = TRUE)

# One try against one server. Returns "ok", or a short reason it failed.
tryMirror <- function(m, query, dest, method) {
  tmp <- paste0(dest, ".part")
  url <- paste0(m, "?data=", URLencode(query, reserved = TRUE))
  t0 <- Sys.time()
  err <- tryCatch({
    suppressWarnings(download.file(url, tmp, mode = "wb", method = method, quiet = TRUE, headers = requestHeaders)); NULL
  }, error = function(e) conditionMessage(e))
  secs <- as.numeric(Sys.time() - t0, units = "secs")
  if (is.null(err) && !is.null(readTile(tmp))) { file.rename(tmp, dest); return(sprintf("ok (%.0f s)", secs)) }
  reason <- if (!is.null(err)) err else if (file.exists(tmp)) {
    gsub("\\s+", " ", substr(paste(readLines(tmp, n = 15, warn = FALSE), collapse = " "), 1, 160))
  } else "no reply"
  unlink(tmp)
  sprintf("failed after %.0f s: %s", secs, reason)
}

# Which servers answer at all, and by which download method? A tiny query, so a
# dead server costs seconds, not hours.
message("Checking Overpass servers...")
routes <- expand.grid(mirror = mirrors, method = downloadMethods, stringsAsFactors = FALSE)
routes$ok <- vapply(seq_len(nrow(routes)), function(i) {
  oldT <- options(timeout = 30); on.exit(options(oldT))
  probe <- file.path(tileDir, "probe.json")
  r <- tryMirror(routes$mirror[i], "[out:json];node(1);out;", probe, routes$method[i]); unlink(probe)
  logLine("probe %s via %s: %s", routes$mirror[i], routes$method[i], r)
  message("  ", routes$mirror[i], " via ", routes$method[i], ": ", r)
  startsWith(r, "ok")
}, logical(1))
if (!any(routes$ok)) stop("No Overpass server answered by any download method. Try opening ",
                          mirrors[1], "?data=[out:json];node(1);out; in a browser on this computer: ",
                          "if it fails there too, this network blocks Overpass (try another network).")
routes <- routes[routes$ok & !duplicated(routes$mirror), ]  # one working method per server

# Passes: each pass tries every missing tile once per live server, so one stubborn
# tile can't hold up the rest. Later passes wait longer between tries.
for (pass in 1:4) {
  todo <- which(!file.exists(tiles$file))
  if (!length(todo)) break
  message(sprintf("Pass %d: %d tiles to fetch from %d server(s)", pass, length(todo), nrow(routes)))
  for (k in seq_along(todo)) {
    i <- todo[k]
    q <- overpassQuery(tiles$w[i], tiles$s[i])
    if (!any(routes$ok)) stop("Every server has refused the requests. Wait a few hours and rerun; cached tiles are kept.")
    for (j in which(routes$ok)) {
      m <- routes$mirror[j]
      r <- tryMirror(m, q, tiles$file[i], routes$method[j])
      logLine("tile %g,%g %s: %s", tiles$w[i], tiles$s[i], m, r)
      if (startsWith(r, "ok")) break
      if (grepl("406|Not Acceptable|403|Forbidden", r)) {      # refused: don't risk a ban
        message("  ", m, " refused the request; dropping it for this run")
        routes$ok[j] <- FALSE
      }
      if (grepl("429|Too Many|rate_limited", r)) Sys.sleep(60)  # server says slow down
    }
    if (k %% 10 == 0) message(sprintf("  %d of %d tried; %d of %d tiles cached", k, length(todo),
                                      sum(file.exists(tiles$file)), nrow(tiles)))
    Sys.sleep(1 + pass)  # be polite to the public servers
  }
  if (pass < 4 && any(!file.exists(tiles$file))) Sys.sleep(60 * pass)
}
missing <- !file.exists(tiles$file)
if (any(missing)) {
  stop(sum(missing), " tiles still missing after 4 passes. Send me ", logFile,
       " (it says why each try failed). Rerunning keeps every cached tile.")
}

# ---- 3. Ways that cross a barrier river -----------------------------------------
ways <- list()
for (f in tiles$file) {
  for (el in readTile(f)$elements) {
    if (el$type != "way" || length(el$geometry) < 2) next
    id <- as.character(el$id)
    if (!is.null(ways[[id]])) next  # the same way from a neighboring tile
    tg <- el$tags
    if (!is.null(tg$highway) && tg$highway %in% skipHighway) next
    xy <- do.call(rbind, lapply(el$geometry, function(p) c(p$lon, p$lat)))
    ways[[id]] <- list(osmId = paste0("way/", id),
                       name = if (!is.null(tg$name)) tg$name else if (!is.null(tg$ref)) tg$ref else NA_character_,
                       type = if (identical(tg$route, "ferry")) "ferry" else "bridge",
                       geom = st_linestring(xy))
  }
}
waysSf <- st_sf(osmId = vapply(ways, `[[`, "", "osmId"),
                name = vapply(ways, function(w) as.character(w$name), ""),
                type = vapply(ways, `[[`, "", "type"),
                geometry = st_sfc(lapply(ways, `[[`, "geom"), crs = 4326))
message(sprintf("%d bridge ways and %d ferry ways at least %d m long near the rivers",
                sum(waysSf$type == "bridge"), sum(waysSf$type == "ferry"), minCrossingLengthM))

found <- rbind(findRiverCrossings(waysSf[waysSf$type == "bridge", ], rivers, "bridge"),
               findRiverCrossings(waysSf[waysSf$type == "ferry", ], rivers, "ferry"))
crossings <- mergeCrossings(found)
write.csv(crossings, crossingsPath, row.names = FALSE)
st_write(st_as_sf(crossings, coords = c("lon", "lat"), crs = 4326),
         sub("\\.csv$", ".geojson", crossingsPath), delete_dsn = TRUE, quiet = TRUE)
# Every way that was judged to cross, for checking in QGIS against imagery
crossed <- waysSf[waysSf$osmId %in% found$osmId, ]
st_write(crossed, file.path(dirname(crossingsPath), "crossingWays.geojson"), delete_dsn = TRUE, quiet = TRUE)

# ---- Summary: OSM crossings next to the hand list ---------------------------------
rivs <- sort(unique(c(crossings$river, bridges$river)))
summary <- data.frame(river = rivs,
  osmBridges = vapply(rivs, function(r) sum(crossings$river == r & crossings$type == "bridge"), 0),
  osmFerries = vapply(rivs, function(r) sum(crossings$river == r & crossings$type == "ferry"), 0),
  handList = vapply(rivs, function(r) sum(bridges$river == r), 0))
print(summary, row.names = FALSE)
cat(sprintf("Wrote %d crossings (%d bridges, %d ferries) to %s\n", nrow(crossings),
            sum(crossings$type == "bridge"), sum(crossings$type == "ferry"), crossingsPath))
cat("Check crossingWays.geojson in QGIS for anything that isn't really a river crossing.\n")
