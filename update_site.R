#!/usr/bin/env Rscript
# Refresh the data behind https://favstats.github.io/reclamer/
#
# 1. Fetch what is new from PolitiekeReclame.nl, Ster and DPG Media.
# 2. Add it to archive/. Nothing is ever removed: DPG only serves the last
#    12 months, so the archive is the only full record.
# 3. Write docs/data/ads.json, which docs/index.html reads.
#
# If one source fails, its archive is used as it was and the run exits with
# status 1 after the other sources are saved.

suppressPackageStartupMessages({
  library(dplyr)
  library(jsonlite)
})
Sys.setlocale("LC_ALL", "en_US.UTF-8")
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f, encoding = "UTF-8")

dir.create("archive", showWarnings = FALSE)
dir.create("docs/data", showWarnings = FALSE, recursive = TRUE)
failed <- character()

read_archive <- function(name) {
  path <- file.path("archive", paste0(name, ".json"))
  if (file.exists(path)) as_tibble(fromJSON(path)) else tibble()
}
write_archive <- function(x, name) {
  write_json(x, file.path("archive", paste0(name, ".json")), auto_unbox = TRUE, na = "null", digits = NA, pretty = FALSE)
  x
}
# Run one source. Keep the old archive if it fails or returns nothing.
refresh <- function(name, fetch_new) {
  old <- read_archive(name)
  tryCatch({
    new <- fetch_new(old)
    if (nrow(new) < nrow(old)) stop("fewer rows than the archive")
    cat(sprintf("%-18s %5d rows (%+d)\n", name, nrow(new), nrow(new) - nrow(old)))
    write_archive(new, name)
  }, error = function(e) {
    cat(sprintf("%-18s FAILED: %s\n", name, conditionMessage(e)))
    failed <<- c(failed, name)
    old
  })
}

# --- PolitiekeReclame.nl: only fetch declarations that are new or changed ----
pr <- refresh("politiekereclame", function(old) {
  listed <- fetch_ads("politiekereclame", all = TRUE, sleep = 0.1)
  known <- if (nrow(old)) paste(old$public_id, old$published_at) else character()
  wanted <- unique(listed$public_id[!paste(listed$public_id, listed$published_at) %in% known])
  fresh <- fetch_statements(wanted)
  if (nrow(fresh) != length(wanted)) stop("some declarations could not be fetched")
  bind_rows(fresh, if (nrow(old)) filter(old, !public_id %in% wanted)) |> arrange(public_id)
})

# --- Ster: only read PDFs that are not in the archive ------------------------
ster <- refresh("ster", function(old) {
  listed <- list_ster_statements()
  wanted <- listed[!listed$url %in% old[["url"]], ]
  read_one <- function(url) {
    pdf <- tempfile(fileext = ".pdf")
    on.exit(unlink(pdf))
    httr2::request(url) |> httr2::req_user_agent(create_user_agent()) |>
      httr2::req_retry(max_tries = 3) |> httr2::req_perform(path = pdf)
    Sys.sleep(0.1)
    parse_ster_statement(pdf)
  }
  if (nrow(wanted) == 0) return(old)
  bind_rows(bind_cols(wanted, bind_rows(lapply(wanted$url, read_one))), old) |> arrange(url)
})

# --- DPG Media: a rolling 12 months, so add to what we have ------------------
tidy_dpg <- function(x) {
  transmute(x, id, sponsor = coalesce(sponsorName, payerName), start = publicationStartDate,
            end = publicationEndDate, budget_low = budgetLowerBound, budget_high = budgetUpperBound,
            channel, context = campaignContextType)
}
dpg <- refresh("dpgmedia", function(old) {
  rows <- list(tidy_dpg(fetch_ads("dpgmedia")), old)
  # Older snapshots, if this copy of the project has them
  for (path in c("data/api_data_dpgmedia.rds", "dpg_response_sample.rds")) {
    if (file.exists(path) && file.size(path) > 0) {
      x <- readRDS(path)
      rows <- c(rows, list(tidy_dpg(if (is.data.frame(x)) x else convert_dpgmedia_to_tibble(x))))
    }
  }
  bind_rows(rows) |> distinct(id, .keep_all = TRUE) |> arrange(id)
})

# --- Website data ------------------------------------------------------------
flags <- utils::read.csv("archive/flags.csv", encoding = "UTF-8")
rows <- bind_rows(site_rows_politiekereclame(pr), site_rows_ster(ster), site_rows_dpg(dpg)) |>
  mutate(party = classify_advertiser(advertiser, election, start),
         flag = flags$reason[match(id, flags$id)]) |>
  arrange(source, desc(total), id)

stopifnot(!anyNA(rows$total), !anyNA(rows$party), !anyDuplicated(paste(rows$source, rows$id)))

previous <- if (file.exists("docs/data/ads.json")) read_json("docs/data/ads.json")$updated else list()
now <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
updated <- lapply(c(pr = "politiekereclame", ster = "ster", dpg = "dpgmedia"), function(s) now)
for (s in failed) {
  key <- c(politiekereclame = "pr", ster = "ster", dpgmedia = "dpg")[[s]]
  updated[key] <- list(previous[[key]])
}

records <- lapply(seq_len(nrow(rows)), function(i) {
  r <- rows[i, ]
  out <- list(s = r$source, id = r$id, a = r$advertiser, n = r$campaign, p = r$party, e = r$election,
              d0 = r$start, d1 = r$end, t = r$total, m = r$part, c = I(r$channels[[1]]),
              x = r$amounts[[1]], u = r$url, f = r$flag)
  out[!vapply(out, function(v) is.null(v) || (length(v) == 1 && is.na(v)), logical(1))]
})
write_json(list(updated = updated, rows = records), "docs/data/ads.json", auto_unbox = TRUE, digits = 2)

cat("\nWebsite data:", nrow(rows), "rows,", round(file.size("docs/data/ads.json") / 1024), "KB\n")
print(as.data.frame(rows |> group_by(source) |> summarise(rows = n(), total = sum(total), part = sum(part))))
if (length(failed)) quit(status = 1)
