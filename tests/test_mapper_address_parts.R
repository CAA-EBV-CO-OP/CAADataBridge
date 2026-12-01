# Checks for the Column Mapper's Address card on an export that has street parts and no whole-address column
# (2026-11-12: a CRMLS / RESO file has StreetNumber, StreetNumberNumeric, StreetName, StreetSuffix...; the Full
# Address card showed "Missing" with nothing offered). The parts are now suggested in order, the street-number
# column is chosen by how many rows it fills, and the join at finalize no longer pads a numeric street number.
# Made-up data only. Run from the repo root:  Rscript tests/test_mapper_address_parts.R
db <- file.path("R", "modules", "databridge")
fails <- 0L
check <- function(ok, what) { cat(if (isTRUE(ok)) "ok   " else { fails <<- fails + 1L; "FAIL " }, what, "\n", sep = "") }
options(scipen = 0)   # the Column Mapper process's setting, whatever this session had

# only the helpers: databridge_global.R as a whole attaches the mapper's UI packages
ex <- parse(file.path(db, "databridge_global.R"), keep.source = FALSE)
need <- c("detect_address_columns", "filled_street_number_column", "suggest_address_components", "join_source_columns",
          "address_unit_columns", "assemble_address")
for (fn in need) {
  def <- Filter(function(x) is.call(x) && identical(x[[1]], as.name("<-")) && identical(x[[2]], as.name(fn)), ex)
  check(length(def) == 1, sprintf("databridge_global.R defines %s() once", fn))
  if (length(def) != 1) quit(status = 1)   # nothing below can run without it
  eval(def[[1]])
}

# a CRMLS-shaped file: StreetNumber on 2 rows of 12, StreetNumberNumeric on all, StreetDirPrefix empty
n <- 12
d <- data.frame(
  ListingId = sprintf("T%03d", 1:n),
  StreetNumber = c("12", "1204", rep(NA, n - 2)),
  StreetNumberNumeric = c(12, 1204, 7, 30511, 88, 9, 450, 16, 2, 77, 301, 5),
  StreetDirPrefix = NA_character_,
  StreetName = c("Main", "Oak", "Birch", "Canyon View", "Elm", "Cedar", "Pine", "Maple", "Ash", "Fir", "Alder", "Juniper"),
  StreetSuffix = c("St", "Ave", "Ln", "Dr", "St", "Ct", "Rd", "Way", "St", "Pl", "Ave", "Ter"),
  StreetDirSuffix = c("", "", "N", rep("", n - 3)),
  UnitNumber = c(NA, "4", rep(NA, n - 2)),
  City = "Testville", PostalCode = "90000", stringsAsFactors = FALSE)
parts <- suggest_address_components(d, names(d))
check(identical(parts, c("StreetNumberNumeric", "StreetName", "StreetSuffix", "StreetDirSuffix", "UnitNumber")),
      "parts come back in RESO order: number, name, suffix, direction suffix, unit")
check(!"StreetDirPrefix" %in% parts, "an empty StreetDirPrefix is left out")
check(!any(c("City", "PostalCode", "ListingId") %in% parts), "city, postal code and other columns are not street parts")
check(identical(filled_street_number_column(d, names(d)), "StreetNumberNumeric"),
      "the street-number column is the filled one (StreetNumberNumeric 12 of 12, StreetNumber 2 of 12)")
check(identical(detect_address_columns(names(d))$street_number, "StreetNumber"),
      "before: by name alone the nearly empty StreetNumber was taken")

d2 <- d; d2$StreetNumber <- as.character(d$StreetNumberNumeric); d2$StreetNumberNumeric[4:n] <- NA
check(identical(suggest_address_components(d2, names(d2))[1], "StreetNumber"), "the other way round: StreetNumber when it is the filled one")
d3 <- d; d3$StreetNumber <- as.character(d$StreetNumberNumeric)
check(identical(filled_street_number_column(d3, names(d3)), "StreetNumber"), "equally filled: StreetNumber, the order by name")
d4 <- d; d4$StreetDirPrefix <- c("N", rep(NA, n - 1))
check(identical(suggest_address_components(d4, names(d4))[1:3], c("StreetNumberNumeric", "StreetDirPrefix", "StreetName")),
      "a StreetDirPrefix with values goes between number and name")
check(identical(suggest_address_components(d[, c("StreetNumberNumeric", "StreetName")], c("StreetNumberNumeric", "StreetName")),
                c("StreetNumberNumeric", "StreetName")), "number and name alone are enough")
check(identical(suggest_address_components(setNames(d, sub("^Street", "Street ", names(d))), sub("^Street", "Street ", names(d)))[1:2],
                c("Street NumberNumeric", "Street Name")), "headers written with spaces are recognised")

# nothing to suggest
none <- character(0)
check(identical(suggest_address_components(d[, setdiff(names(d), "StreetName")], setdiff(names(d), "StreetName")), none), "no street name column: nothing suggested")
check(identical(suggest_address_components(d[, setdiff(names(d), c("StreetNumber", "StreetNumberNumeric"))],
                                           setdiff(names(d), c("StreetNumber", "StreetNumberNumeric"))), none), "no street number column: nothing suggested")
d5 <- d; d5$StreetName <- ""
check(identical(suggest_address_components(d5, names(d5)), none), "an empty street name column: nothing suggested")
d6 <- d; d6$StreetNumber <- NA; d6$StreetNumberNumeric <- NA_real_
check(identical(suggest_address_components(d6, names(d6)), none), "empty street number columns: nothing suggested")
check(identical(suggest_address_components(d, character(0)), none), "every column excluded (None of These Match): nothing suggested")
check(identical(suggest_address_components(d, setdiff(names(d), "StreetNumberNumeric"))[1], "StreetNumber"),
      "only StreetNumberNumeric excluded: the remaining StreetNumber is used")
check(identical(suggest_address_components(NULL, names(d)), none), "no dataset: nothing suggested")

# a file with a whole-address column: the mapper's own single-column suggestion is used and the parts are not
# needed. The server asks for the parts only when suggestion_cache() has nothing for Address.
src <- readLines(file.path(db, "databridge_server.R"), warn = FALSE)
check(any(grepl('address_parts_suggested <- if (is.null(cache[["Address"]])) {', src, fixed = TRUE)),
      "databridge_server.R asks for the parts only when no single column is suggested for Address")
check(sum(grepl("address_parts_suggested", src, fixed = TRUE)) >= 4, "the parts feed the Address card and its class filter")
check(!any(grepl("suggestion_cache\\(.*address_parts", src)), "the parts are not written into suggestion_cache()")
w <- data.frame(ListingId = c("T001", "T002"), UnparsedAddress = c("12 Main St", "1204 Oak Ave #4"), City = "Testville", stringsAsFactors = FALSE)
check(identical(suggest_address_components(w, names(w)), none), "a file with only a whole-address column has no parts to suggest")

# the join at finalize
old_join <- function(data, cols, sep = " ") apply(data[, cols, drop = FALSE], 1, function(row) {   # the join before the fix
  paste(row[!is.na(row) & nzchar(trimws(as.character(row)))], collapse = sep) })
before <- unname(old_join(d, parts)); after <- join_source_columns(d, parts)
check(any(grepl("^ | {2,}", before)), "before: a numeric street number gave leading or doubled spaces")
check(!any(grepl("^ | $| {2,}", after)), "joined addresses have no leading, trailing or doubled spaces")
check(identical(after[1:4], c("12 Main St", "1204 Oak Ave 4", "7 Birch Ln N", "30511 Canyon View Dr")),
      "joined addresses read number, name, suffix, direction suffix, unit; blanks left out")
check(all(grepl("^[0-9]+ ", after)), "every joined address starts with its house number")
check(identical(join_source_columns(d, parts, ", ")[2], "1204, Oak, Ave, 4"), "another separator is used as given")
m <- data.frame(a = c(100000, 2500000, 12.5, NA), b = c(" Main ", "Oak", NA, ""), c = factor(c("St", "Ave", "Ln", "")), stringsAsFactors = FALSE)
check(identical(join_source_columns(m, c("a", "b", "c")), c("100000 Main St", "2500000 Oak Ave", "12.5 Ln", "")),
      "large numbers are written out (not 1e+05), text is trimmed, NA and blank parts are left out")
check(identical(join_source_columns(d[1, ], parts), "12 Main St") && identical(join_source_columns(d[0, ], parts), character(0)),
      "one row and no rows")
r <- as.data.frame(readr::read_csv(I("StreetNumberNumeric,StreetName,StreetSuffix\n5,Elm,St\n12345,Oak,Ave\n"), show_col_types = FALSE))
check(is.numeric(r$StreetNumberNumeric) && identical(join_source_columns(r, names(r)), c("5 Elm St", "12345 Oak Ave")),
      "from a CSV, where the street number is read as a number")
check(any(grepl("merged_data <- join_source_columns(", src, fixed = TRUE)),
      "databridge_server.R joins multi-column mappings through join_source_columns()")

# the unit number in the Address join is written "#501", as the Known MLS feed recipes write it
check(identical(address_unit_columns(parts), "UnitNumber") && identical(address_unit_columns(c("StreetName", "City")), character(0)),
      "the unit column among the joined columns is found by name; none when there is none")
hashed <- join_source_columns(d, parts, unit_cols = address_unit_columns(parts))
check(identical(hashed[1:4], c("12 Main St", "1204 Oak Ave #4", "7 Birch Ln N", "30511 Canyon View Dr")),
      "Address join: the unit is written #4; rows without a unit are unchanged")
check(identical(hashed[d$UnitNumber == "" | is.na(d$UnitNumber)], after[d$UnitNumber == "" | is.na(d$UnitNumber)]) && !any(grepl("#$", hashed)),
      "no # is added where the unit is blank")
u <- data.frame(n = 1:8, s = "Elm St", UnitNumber = c("501", "A204", "5B", "#12", "Unit 3", "apt 2B", "Ste 100", NA), stringsAsFactors = FALSE)
check(identical(join_source_columns(u, names(u), unit_cols = "UnitNumber"),
                c("1 Elm St #501", "2 Elm St #A204", "3 Elm St #5B", "4 Elm St #12", "5 Elm St Unit 3", "6 Elm St apt 2B", "7 Elm St Ste 100", "8 Elm St")),
      "#501, #A204, #5B; a unit that already says #, Unit, Apt or Ste is left as written")
un <- data.frame(n = c(10, 20), s = "Oak Ave", UnitNumber = c(501, NA))
check(identical(join_source_columns(un, names(un), unit_cols = "UnitNumber"), c("10 Oak Ave #501", "20 Oak Ave")), "a unit column read as numbers")
check(identical(join_source_columns(u[1, ], names(u)), "1 Elm St 501"), "without unit_cols (every other multi-column mapping) nothing is added")
check(sum(grepl('if (identical(target_name, "Address")) address_unit_columns(', src, fixed = TRUE)) == 2,
      "only the Address join asks for it: at finalize and in the preview window")
fa <- assemble_address(data.frame(StreetNumber = "12", StreetName = "Main", UnitNumber = c("4", "Unit 9"), stringsAsFactors = FALSE),
                       street_number_col = "StreetNumber", street_name_col = "StreetName", unit_number_col = "UnitNumber", include_city_state_zip = FALSE)
check(identical(fa, c("12 Main #4", "12 Main Unit 9")), "the FullAddress / StreetAddress assembly writes #4 the same way (was \"# 4\")")
check(any(grepl("addr_cols$street_number <- filled_street_number_column(result_data, names(result_data))", src, fixed = TRUE)),
      "the FullAddress / StreetAddress assembly at finalize uses the filled street-number column")

cat(if (fails) sprintf("\n%d FAILED\n", fails) else "\nall passed\n")
if (fails) quit(status = 1)
