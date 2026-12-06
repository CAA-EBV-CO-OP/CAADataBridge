# CAADataBridge (CValR Column Mapper)
# Copyright (C) 2025-2026 CAA-EBV-CO-OP and the CAADataBridge contributors.
# Part of OSASI, the Open Source Appraisal Software Initiative (https://osasi.org).
# SPDX-License-Identifier: AGPL-3.0-or-later
# Free software under the GNU AGPL v3 (or later); distributed WITHOUT ANY WARRANTY.
# Additional terms under AGPL Section 7(b)/(c) (preserved attribution, no misrepresentation
# of origin) are stated in the NOTICE file; licence text in LICENSE.
# Source: https://github.com/CAA-EBV-CO-OP/CAADataBridge
# ============================================================================
# Decision Trees Module - Shiny Module Wrapper
# Wraps the CA-ADF Decision Tree Tool as a Shiny module
# ============================================================================

# Required libraries for Decision Trees module
library(qeML)
library(gt)
library(plotly)
library(lubridate)
library(DT)
library(scales)
library(writexl)
library(readxl)
library(data.table)

#' Decision Trees Module UI
#' @param id Module namespace ID
decisionTreesUI <- function(id) {
  ns <- NS(id)
  source(file.path("R", "modules", "decision_trees", "dt_helpers.R"), local = TRUE)
  source(file.path("R", "modules", "decision_trees", "dt_ui.R"), local = TRUE)
  dt_ui_content(ns)
}

#' Decision Trees Module Server
#' @param id Module namespace ID
#' @param mapped_data Reactive expression returning a data frame from DataBridge (or NULL)
#' @return List with cms_data reactive for downstream consumers
decisionTreesServer <- function(id, mapped_data = NULL) {
  moduleServer(id, function(input, output, session) {
    # Source server logic and run it
    source(file.path("R", "modules", "decision_trees", "dt_server.R"), local = TRUE)
    dt_server_logic(input, output, session, mapped_data)
  })
}
