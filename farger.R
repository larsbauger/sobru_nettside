# ============================================================
# Felles farger, tallformat og interaktive bobler for figurene på nettsiden.
# Bruk: source(here::here("farger.R"))
#
# Fylkesfargene er de samme som i resten av SOBRU-prosjektet
# (r_code_and_results/scripts/sobru_farger.R). Endres de der, må de endres her.
# ============================================================

# Fylker og landet (Wong 2011, fungerer for fargeblinde)
sobru_regioner <- c(
  "Buskerud" = "#0072B2",
  "Vestfold" = "#009E73",
  "Telemark" = "#E69F00",
  "Norge"    = "#CC0000"
)

# USN-lilla fra lys til mørk, til skalaer fra lavt til høyt (kart)
usn_lilla_skala <- colorRampPalette(
  c("#F6F2FF", "#CDB9FC", "#9359EF", "#7800F0", "#2F0B63"),
  space = "Lab"
)

# Prosent på norsk: 9.13 blir "9,1 %"
prosent <- function(x, desimaler = 1) {
  paste0(formatC(x, format = "f", digits = desimaler, decimal.mark = ","), " %")
}

# Gjør en ggplot interaktiv med ryddige bobler.
# Boblen viser bare det som står i «text» i aes(), ikke variabelnavn fra R.
interaktiv <- function(figur) {
  plotly::ggplotly(figur, tooltip = "text") |>
    plotly::layout(hoverlabel = list(bgcolor = "white", align = "left",
                                     font = list(color = "#1E1433", size = 14))) |>
    plotly::style(hoverlabel = list(bgcolor = "white")) |>
    # Skjuler verktøylinja, som ellers legger seg over figuren
    plotly::config(displayModeBar = FALSE)
}
