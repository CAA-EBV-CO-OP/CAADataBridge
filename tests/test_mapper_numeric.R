# Checks for the Column Mapper's number reading (2026-11-11: a tester's "2. Price Distribution Histogram"
# showed two sales at $0). The charts and the price-per-sqft columns turned a numeric price into text before
# cleaning it; R writes 7000000 as "7e+06", and stripping the non-digits from that gave 706. The Data Mapper
# runs as its own app, where R's default number format applies (an app that sets scipen = 999 would hide the problem).
# Made-up data only. Run from the repo root:  Rscript tests/test_mapper_numeric.R
db <- file.path("R", "modules", "databridge")
fails <- 0L
check <- function(ok, what) { cat(if (isTRUE(ok)) "ok   " else { fails <<- fails + 1L; "FAIL " }, what, "\n", sep = "") }
options(scipen = 0)   # the Column Mapper process's setting, whatever this session had

# only the helper: databridge_global.R as a whole attaches the mapper's UI packages
ex <- parse(file.path(db, "databridge_global.R"), keep.source = FALSE)
def <- Filter(function(x) is.call(x) && identical(x[[1]], as.name("<-")) && identical(x[[2]], as.name("to_numeric_loose")), ex)
check(length(def) == 1, "databridge_global.R defines to_numeric_loose() once")
if (length(def) != 1) quit(status = 1)   # nothing below can run without it
eval(def[[1]])

old <- function(x) suppressWarnings(as.numeric(gsub("[^0-9.-]", "", as.character(x))))   # the reading before the fix
price <- c(7000000, 3000000, 2769000, 3500000, 500000, 1250000)
check(identical(old(price)[1:2], c(706, 306)), "before: 7,000,000 and 3,000,000 as numbers were read as 706 and 306")
check(identical(to_numeric_loose(price), price), "numeric prices come back unchanged, whole millions included")
check(identical(to_numeric_loose(as.integer(price)), price), "integer prices come back as the same numbers")

# the path a mapped file takes: read_csv gives a numeric column, the histogram keeps prices above 0
f <- tempfile(fileext = ".csv")
d <- data.frame(ListingId = sprintf("T%03d", 1:8), ClosePrice = c(2769000, 3000000, 3150000, 3500000, 4200000, 5000000, 5250000, 7000000))
readr::write_csv(d, f)
r <- as.data.frame(readr::read_csv(f, show_col_types = FALSE))
p <- to_numeric_loose(r$ClosePrice); p <- p[!is.na(p) & p > 0]
check(is.numeric(r$ClosePrice) && length(p) == 8 && min(p) == 2769000 && max(p) == 7000000,
      "8 made-up sales from a CSV: lowest 2,769,000, highest 7,000,000, none near 0")
check(mean(p) == mean(d$ClosePrice) && median(p) == median(d$ClosePrice), "the chart's mean and median are those of the file")
check(min(old(r$ClosePrice)) < 1000, "before: the same file gave prices under 1,000 (the bar at $0)")

# text columns still read as before
check(identical(to_numeric_loose(c("$1,250,000", "7,000,000", " 450000 ", "1,234 sqft", "", NA, "n/a")),
                c(1250000, 7000000, 450000, 1234, NA, NA, NA)), "text prices: $ and commas, spaces, a unit, blank, NA and words")
check(identical(to_numeric_loose(c("7e+06", "1.5e3")), c(7000000, 1500)), "text already in exponent form is read as the number it means")
check(identical(to_numeric_loose(factor(c("$500,000", "600000"))), c(500000, 600000)), "a factor column is read by its labels")
check(identical(to_numeric_loose(c("-5", "2.5")), c(-5, 2.5)), "negative and decimal text")
check(identical(to_numeric_loose(character(0)), numeric(0)) && identical(to_numeric_loose(c(NA, NA)), c(NA_real_, NA_real_)),
      "empty and all-blank columns")

# no chart or derived column in the mapper goes back to cleaning as.character() of a column
src <- readLines(file.path(db, "databridge_server.R"), warn = FALSE)
check(!any(grepl('gsub("[^0-9.-]", "", as.character(', src, fixed = TRUE)), "databridge_server.R has no text-strip of as.character() left")
check(sum(grepl("to_numeric_loose(", src, fixed = TRUE)) >= 14, "databridge_server.R reads its chart and price-per-unit numbers through to_numeric_loose()")

cat(if (fails) sprintf("\n%d FAILED\n", fails) else "\nall passed\n")
if (fails) quit(status = 1)
