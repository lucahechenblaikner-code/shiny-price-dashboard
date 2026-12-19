# This file allows packrat (used by rsconnect during deployment) to pick up dependencies.
library(rhino)
library(treesitter)
library(treesitter.r)

# Dashboard-Abhaengigkeiten
library(box)
library(sass)
library(bsicons)
library(bslib)
library(config)
library(dplyr)
library(echarts4r)
library(htmltools)
library(htmlwidgets)
library(openssl)
library(reactable)
library(shiny)
library(tidyr)

# Nur fuer die Tests -- diese Datei wird nie ausgefuehrt, sondern von renv
# ausgelesen (siehe .renvignore).
library(testthat)
library(withr)
