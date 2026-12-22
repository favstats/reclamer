# Turn the three archives into the rows the website shows.

national_parties <- c(
  PVV = "\\bpvv\\b|partij voor de vrijheid",
  PvdD = "partij ?voor ?de ?dieren|\\bpvdd\\b|\\bpink!?\\b",
  VVD = "vvd|volkspartij voor vrijheid",
  PRO = "groen ?links|pvda|partij van de arbeid|^progressief nederland|^pro nederland",
  D66 = "d ?'?66|democraten 66",
  CDA = "\\bcda|cda\\b|christen.? ?democrat",
  SP = "\\bsp\\b|socialistische partij",
  FvD = "\\bfvd\\b|forum voor democratie",
  NSC = "\\bnsc\\b|nieuw sociaal contract",
  CU = "christen ?-?unie|\\bcu\\b",
  SGP = "\\bsgp|staatkundig gereformeerde",
  DENK = "\\bdenk\\b",
  JA21 = "ja21|conservatieve liberalen",
  Volt = "\\bvolt\\b",
  BBB = "\\bbbb\\b|boer ?burger ?beweging",
  BIJ1 = "\\bbij1\\b",
  `50PLUS` = "50 ?plus"
)

# Who is behind an ad: a national party, "local" (local and smaller parties),
# "gov" (councils and other public bodies) or "org" (everyone else).
classify_advertiser <- function(name, election, start = NA) {
  x <- tolower(gsub(".", "", name, fixed = TRUE))
  has <- function(pattern) !is.na(x) & grepl(pattern, x, perl = TRUE)

  hits <- vapply(national_parties, has, logical(length(x)))
  hits <- matrix(hits, nrow = length(x), dimnames = list(NULL, names(national_parties)))
  # GroenLinks-PvdA became PRO in March 2026. Older "PRO <town>" lists are local.
  hits[, "PRO"] <- hits[, "PRO"] | (has("^pro |fractieondersteuning pro ") & !is.na(start) & as.character(start) >= "2026-03-26")
  party <- ifelse(rowSums(hits) > 0, colnames(hits)[max.col(hits, ties.method = "first")], NA)
  party[hits[, "CU"] & hits[, "SGP"]] <- "CU-SGP"

  gov <- has("^gemeente(?! ?belang)|^ministerie |^gemeenteraad|griffie|^provincie |^raad het|^directorate|europees parlement|^vereniging (van )?nederlandse gemeenten")
  org <- has(paste0(
    "^stichting(?!.*(fractie|lokaal apeldoorn|voor ons nederland))|\\bbv$|^centercom|^colouring media|parkmanagement|sportvisunie|",
    "zonnebloem|^comit|^bewonersvereniging|cultuurschakel|woonbond|umfang|studio|eigen huis|messaging|",
    "cli.ntenbelang|vereniging van journalisten|^geen$"
  ))
  partyish <- has("belang|leefbaar|lokaal|partij|^ons |dorpsvisie|^fnp|^bvnl|nieuw elan|voor ?ons ?nederland|vrede voor dieren|^lijst|bbbondgenoot")
  local <- !org & (election %in% c("gr26", "ps27") | partyish)

  ifelse(!is.na(party), party, ifelse(gov, "gov", ifelse(local, "local", "org")))
}

# Dates are typed by advertisers. Repair years with a slipped digit ("0026",
# "52025"), and drop an end date that falls before the start.
clean_dates <- function(start, end) {
  fix <- function(x) {
    x <- sub("^00(2[5-9])-", "20\\1-", x)
    x <- sub("^\\d(20\\d\\d)-", "\\1-", x)
    ifelse(grepl("^20\\d\\d-\\d\\d-\\d\\d$", x), x, NA)
  }
  start <- fix(start)
  end <- fix(end)
  list(start = start, end = ifelse(!is.na(start) & !is.na(end) & end < start, NA, end))
}

site_rows_politiekereclame <- function(archive) {
  themes <- c("Tweede Kamerverkiezingen 2025" = "tk25", "Gemeenteraadsverkiezingen 2026" = "gr26",
              "Provinciale Statenverkiezingen 2027" = "ps27")
  media <- c("TV" = "tv", "Radio en podcast" = "radio", "Dagbladen" = "daily",
             "Huis-aan-huis-bladen en nieuwsbladen" = "local", "Huis aan Huisblad" = "local",
             "Magazines" = "mag", "Buitenreclame" = "outdoor", "Online display" = "online")
  election <- unname(themes[archive$theme])
  election[is.na(election)] <- "gen"
  dates <- clean_dates(archive$start, archive$end)
  tibble::tibble(
    source = "pr", id = archive$public_id, advertiser = archive$sponsor, campaign = archive$name,
    election = election, start = dates$start, end = dates$end,
    total = archive$total_euros, part = archive$media_euros,
    channels = lapply(strsplit(archive$media, "|", fixed = TRUE), function(m) {
      keys <- unname(media[trimws(m)])
      unique(ifelse(is.na(keys), "other", keys))
    }),
    amounts = list(NULL),
    url = paste0("https://politiekereclame.nl/transparantie-verklaringen/", archive$public_id)
  )
}

site_rows_ster <- function(archive) {
  keys <- c("tv", "radio", "display", "video")
  x <- archive[order(archive$url), ]

  # Drop a version once a later one covers the same period. D66 also used
  # "version 2" for a separate flight; that one stays.
  replaced <- vapply(seq_len(nrow(x)), function(i) {
    any(x$section == x$section[i] & x$entry == x$entry[i] & !is.na(x$version) & !is.na(x$version[i]) &
          x$version > x$version[i] & x$start <= x$end[i])
  }, logical(1))
  x <- x[!replaced, ]

  # Volt filed one online campaign twice, once per buying route: same total,
  # different part for Ster. Count the total once and add up the Ster parts.
  total_cols <- paste0(keys, "_total")
  paid_cols <- paste0(keys, "_paid")
  key <- do.call(paste, c(x[c("section", "advertiser", "start", "end", total_cols)], sep = "|"))
  for (k in unique(key[duplicated(key)])) {
    same <- which(key == k)
    x[same[1], paid_cols] <- as.list(colSums(x[same, paid_cols]))
  }
  x <- x[!duplicated(key), ]

  election <- ifelse(grepl("^Tweede Kamerverkiezingen", x$subject), "tk25",
                     ifelse(grepl("^Gemeenteraadsverkiezingen", x$subject), "gr26",
                            ifelse(grepl("^Provinciale Staten", x$subject), "ps27", "gen")))
  tibble::tibble(
    source = "ster", id = basename(dirname(x$url)), advertiser = x$sponsor, campaign = x$subject,
    election = election, start = x$start, end = x$end,
    total = rowSums(x[total_cols]), part = rowSums(x[paid_cols]),
    channels = lapply(seq_len(nrow(x)), function(i) keys[unlist(x[i, total_cols]) > 0]),
    amounts = lapply(seq_len(nrow(x)), function(i) {
      lapply(stats::setNames(keys, keys), function(k) c(x[[paste0(k, "_total")]][i], x[[paste0(k, "_paid")]][i]))
    }),
    url = x$url
  )
}

site_rows_dpg <- function(archive) {
  election <- dplyr::case_when(
    archive$context == "NL_GEMEENTERAAD" ~ "gr26",
    archive$context == "NL_PROVINCIALE_STATEN" ~ "ps27",
    archive$context == "NL_TWEEDE_KAMER" & archive$start < "2025-12-01" ~ "tk25",
    TRUE ~ "gen"
  )
  # DPG only gives a bracket. Use the middle; for "over 10,000" the lower bound.
  low <- ifelse(is.na(archive$budget_low), 1, archive$budget_low)
  high <- ifelse(is.na(archive$budget_high), low, archive$budget_high)
  tibble::tibble(
    source = "dpg", id = archive$id, advertiser = archive$sponsor, campaign = NA_character_,
    election = election, start = archive$start, end = archive$end,
    total = (low + high) / 2, part = NA_real_,
    channels = as.list(tolower(archive$channel)), amounts = list(NULL), url = NA_character_
  )
}
