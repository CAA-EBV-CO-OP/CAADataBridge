# CAADataBridge (CValR Column Mapper)
# Copyright (C) 2025-2026 CAA-EBV-CO-OP and the CAADataBridge contributors.
# Part of OSASI, the Open Source Appraisal Software Initiative (https://osasi.org).
# SPDX-License-Identifier: AGPL-3.0-or-later
# Free software under the GNU AGPL v3 (or later); distributed WITHOUT ANY WARRANTY.
# Additional terms under AGPL Section 7(b)/(c) (preserved attribution, no misrepresentation
# of origin) are stated in the NOTICE file; licence text in LICENSE.
# Source: https://github.com/CAA-EBV-CO-OP/CAADataBridge
# ============================================================================
# CAA Collaborative - Host Application Entrypoint
# Combines CAADataBridge (Column Mapper) and Decision Trees into one app
# ============================================================================

# Core Shiny framework
library(shiny)
library(bslib)
library(tidyverse)
library(shinyjs)

# Source shared utilities
for (f in list.files("R/shared", pattern = "\\.R$", full.names = TRUE)) {
  source(f, local = FALSE)
}

# Source module definitions
source("R/modules/databridge/databridge_module.R")
source("R/modules/decision_trees/dt_module.R")

# Source host app
source("R/host/host_ui.R")
source("R/host/host_server.R")

# Launch
shinyApp(ui = host_ui, server = host_server)
