# CAADataBridge (CValR Column Mapper)
# Copyright (C) 2025-2026 CAA-EBV-CO-OP and the CAADataBridge contributors.
# Part of OSASI, the Open Source Appraisal Software Initiative (https://osasi.org).
# SPDX-License-Identifier: AGPL-3.0-or-later
# Free software under the GNU AGPL v3 (or later); distributed WITHOUT ANY WARRANTY.
# Additional terms under AGPL Section 7(b)/(c) (preserved attribution, no misrepresentation
# of origin) are stated in the NOTICE file; licence text in LICENSE.
# Source: https://github.com/CAA-EBV-CO-OP/CAADataBridge
# Smoke test: verify the CAADataBridge Shiny app launches without errors
library(shinytest2)

test_that("CAADataBridge app launches successfully", {
  app <- AppDriver$new(
    app_dir = ".",
    name = "app-launch-smoke-test",
    timeout = 30000
  )

  # Verify the app is running and responds
  app$expect_values()

  app$stop()
})
