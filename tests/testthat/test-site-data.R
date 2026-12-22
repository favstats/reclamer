test_that("declarations without media are kept", {
  items <- list(items = list(list(public_id = "a", media = list("TV", "Radio")), list(public_id = "b", media = list()),
                             list(public_id = "c", media = list("TV"))))
  expect_equal(convert_to_tibble(items)$public_id, c("a", "b", "c"))
})

test_that("Dutch amounts are read correctly", {
  expect_equal(parse_euro_nl(c(" 328.160", "52.577,77", "19.000*", "n.v.t.", "10000")), c(328160, 52577.77, 19000, 0, 10000))
})

test_that("dates with typing errors are repaired or dropped", {
  d <- clean_dates(c("52025-10-30", "0026-02-15", "2026-03-04", "nonsense"), c("2026-03-20", "2026-03-18", "2026-02-18", NA))
  expect_equal(d$start, c("2025-10-30", "2026-02-15", "2026-03-04", NA))
  expect_equal(d$end, c("2026-03-20", "2026-03-18", NA, NA))
})

test_that("advertisers land in the right group", {
  who <- function(name, election = "gr26", start = "2026-02-01") classify_advertiser(name, election, start)
  expect_equal(who("GroenLinks-PvdA Rotterdam"), "PRO")
  expect_equal(who("Progressief Nederland (PRO)"), "PRO")
  expect_equal(who("PRO Oisterwijk"), "local")
  expect_equal(who("PRO Weert", "gen", "2026-12-16"), "PRO")
  expect_equal(who("Stichting C.D.A. Zeeland"), "CDA")
  expect_equal(who("ChristenUnie-SGP Dordrecht"), "CU-SGP")
  expect_equal(who("Gemeente Leiden"), "gov")
  expect_equal(who("Gemeente Belang Kampen"), "local")
  expect_equal(who("Oxfam Novib", "tk25"), "org")
  expect_equal(who("Democratisch Zaanstad"), "local")
})

ster_row <- function(version, start, end, tv = 100, paid = 10, url = "x") {
  tibble::tibble(section = "s", entry = 1L, advertiser = "D66", version = version, sponsor = "D66", subject = "Ledenwerving",
                 start = start, end = end, tv_total = tv, radio_total = 0, display_total = 0, video_total = 0,
                 tv_paid = paid, radio_paid = 0, display_paid = 0, video_paid = 0, url = paste0("https://ster.nl/media/", url, "/a.pdf"))
}
test_that("a later Ster version replaces the earlier one", {
  x <- rbind(ster_row(1L, "2026-02-23", "2026-03-18", 100, url = "a"), ster_row(2L, "2026-02-23", "2026-03-18", 120, url = "b"))
  expect_equal(site_rows_ster(x)$total, 120)
})
test_that("a 'version 2' for a later period is a separate campaign", {
  x <- rbind(ster_row(1L, "2026-11-27", "2026-12-11", url = "a"), ster_row(2L, "2026-12-17", "2026-12-31", 50, url = "b"))
  expect_equal(sort(site_rows_ster(x)$total), c(50, 100))
})
test_that("one campaign filed per buying route is counted once", {
  x <- rbind(ster_row(NA, "2025-10-10", "2025-10-29", 100, 10, "a"), ster_row(NA, "2025-10-10", "2025-10-29", 100, 25, "b"))
  out <- site_rows_ster(x)
  expect_equal(out$total, 100)
  expect_equal(out$part, 35)
})
test_that("Ster campaigns for the provincial elections are their own theme", {
  x <- ster_row(1L, "2027-02-10", "2027-03-17")
  x$subject <- "Provinciale Statenverkiezingen d.d. 17 maart 2027"
  expect_equal(site_rows_ster(x)$election, "ps27")
})
