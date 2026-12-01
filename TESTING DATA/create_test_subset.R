# CAADataBridge (CValR Column Mapper)
# Copyright (C) 2025-2026 CAA-EBV-CO-OP and the CAADataBridge contributors.
# Part of OSASI, the Open Source Appraisal Software Initiative (https://osasi.org).
# SPDX-License-Identifier: AGPL-3.0-or-later
# Free software under the GNU AGPL v3 (or later); distributed WITHOUT ANY WARRANTY.
# Additional terms under AGPL Section 7(b)/(c) (preserved attribution, no misrepresentation
# of origin) are stated in the NOTICE file; licence text in LICENSE.
# Source: https://github.com/CAA-EBV-CO-OP/CAADataBridge
set.seed(42)
d <- read.csv("C:/Users/pryac/PR-Repo/CAACollaborative/TESTING DATA/MLS Inputdata/2603 26 ave New SFR Data Basic -FINAL.csv", check.names = FALSE)

sold <- d[d[["Status"]] == "Sold", ]
canc <- d[d[["Status"]] == "Cancelled", ]
expr <- d[d[["Status"]] == "Expired", ]
actv <- d[d[["Status"]] == "Active", ]

subset_data <- rbind(
  sold[sample(nrow(sold), 170), ],
  canc[sample(nrow(canc), 15), ],
  expr[sample(nrow(expr), 10), ],
  actv[sample(nrow(actv), 5), ]
)

subset_data <- subset_data[sample(nrow(subset_data)), ]

cat("Final rows:", nrow(subset_data), "\n")
cat("Status breakdown:\n")
print(table(subset_data[["Status"]]))

write.csv(subset_data, "C:/Users/pryac/PR-Repo/CAACollaborative/TESTING DATA/MLS Inputdata/test_200_mixed_status.csv", row.names = FALSE)
cat("Written successfully.\n")
