Sys.setlocale("LC_ALL", "no_NO.UTF-8")
# ============================================================
# Henter SSB-tallene til alle figurene på nettsiden:
#   infograf.qmd (NEET i vår region), ny_dashboard.qmd (Kart), info2.qmd (Utvikling over tid)
#
# KJØRES ÉN GANG I ÅRET, når SSB har publisert nye tall:
#   1. Åpne sobru_nettside.Rproj og kjør hele denne fila.
#   2. Stopper den ikke, er kontrollene bestått og filene under lagret.
#   3. Bygg siden, se på figurene, og publiser. Årstall i figurene oppdateres av seg selv.
#
# Inn:  data/kommunekobling.csv  (gamle kommunenumre -> dagens kommuner)
# Ut:   data/neet_kommuner.csv       (én rad per kommune, år og gruppe)
#       data/neet_fylker.csv   (det samme for de tre fylkene og hele landet)
#       data/kart_grenser.rds    (kommunegrenser fra 2024)
#
# SSB-tabeller: 13556 (kjønn og alder) og 13563 (innvandrere, bare 15-29 år)
# ============================================================

library(tidyverse)
library(sf)
library(PxWebApiData)

kobling <- read_csv(here::here("data/kommunekobling.csv"),
                    col_types = cols(.default = "c"))

# 1. Hent tall fra SSB ----------------------------------------------------
# TOT3 = alle bosatte, NEET/NEET2 = utenfor arbeid, utdanning og tiltak.
# Tid = TRUE gir alle år, så nye år kommer med automatisk.

raa_kjonn_alder <- ApiData12(
  13556,
  Region = kobling$ssb_kode,
  Kjonn = TRUE,
  Alder = TRUE,
  HovArbStyrkStatus = c("TOT3", "NEET"),
  ContentsCode = "Bosatte",
  Tid = TRUE
)

raa_norge <- ApiData12(
  13556,
  Region = "0",
  Kjonn = TRUE,
  Alder = TRUE,
  HovArbStyrkStatus = c("TOT3", "NEET"),
  ContentsCode = "Bosatte",
  Tid = TRUE
)

raa_innvandrere <- ApiData12(
  13563,
  Region = kobling$ssb_kode,
  Alder = "15-29",
  InnvandrKat = "B",
  HovArbStyrkStatus = c("TOT3", "NEET2"),
  ContentsCode = "Bosatte",
  Tid = TRUE
)

# 2. Gi de to tabellene samme kolonner ------------------------------------

kjonn_alder <- raa_kjonn_alder |>
  transmute(ssb_kode = Region, aar = as.integer(Tid), gruppe = "Alle",
            kjonn = kjønn, alder, status = HovArbStyrkStatus, antall = value)

innvandrere <- raa_innvandrere |>
  transmute(ssb_kode = Region, aar = as.integer(Tid), gruppe = "Innvandrere",
            kjonn = "Begge kjønn", alder, status = HovArbStyrkStatus, antall = value)

# 3. Slå sammen til dagens kommuner og regn ut andelen --------------------
# SSB oppgir 0 for kommunenumre som ikke var i bruk et år, så ingen telles dobbelt.

neet_kommuner <- bind_rows(kjonn_alder, innvandrere) |>
  mutate(status = if_else(status == "TOT3", "bosatte", "neet")) |>
  left_join(kobling, by = "ssb_kode") |>
  summarise(antall = sum(antall),
            .by = c(kommunenr, kommune, fylke, aar, gruppe, kjonn, alder, status)) |>
  pivot_wider(names_from = status, values_from = antall) |>
  mutate(neet_andel = round(100 * neet / bosatte, 1))

# Fylkene er summen av dagens kommuner, så grensene er de samme i alle år.
# Landet hentes ferdig fra SSB.

fylker <- neet_kommuner |>
  filter(gruppe == "Alle") |>
  summarise(bosatte = sum(bosatte), neet = sum(neet),
            .by = c(fylke, aar, kjonn, alder))

norge <- raa_norge |>
  transmute(fylke = "Norge", aar = as.integer(Tid), kjonn = kjønn, alder,
            status = if_else(HovArbStyrkStatus == "TOT3", "bosatte", "neet"), antall = value) |>
  pivot_wider(names_from = status, values_from = antall)

neet_fylker <- bind_rows(fylker, norge) |>
  mutate(neet_andel = round(100 * neet / bosatte, 1))

# 4. Kontroller (fila stopper her hvis noe er galt) -----------------------

# a) Alle 41 kommuner har tall for alle år og grupper
rader_per_kommune <- count(neet_kommuner, kommunenr)
stopifnot(
  "Det skal være 41 kommuner" = nrow(rader_per_kommune) == 41,
  "Noen kommuner mangler år eller grupper" = n_distinct(rader_per_kommune$n) == 1,
  "Noen kommuner mangler bosatte" = all(neet_kommuner$bosatte > 0)
)

# b) Sammenslåingen vår er lik SSBs egen. SSB tilbyr «Kommuner 2024, sammenslåtte
#    tidsserier» for tabell 13563, men ikke for 13556. Derfor trengs koblingsfila.
fasit <- ApiData12(
  "https://data.ssb.no/api/v0/no/table/13563",
  Region = list("agg:KommSummer", paste0("K-", unique(kobling$kommunenr))),
  Alder = "15-29",
  InnvandrKat = "B",
  HovArbStyrkStatus = c("TOT3", "NEET2"),
  ContentsCode = "Bosatte",
  Tid = TRUE
) |>
  transmute(kommunenr = str_remove(Region, "K-"), aar = as.integer(Tid),
            status = if_else(HovArbStyrkStatus == "TOT3", "bosatte", "neet"), value) |>
  pivot_wider(names_from = status, values_from = value, names_prefix = "ssb_")

sammenlignet <- neet_kommuner |>
  filter(gruppe == "Innvandrere") |>
  inner_join(fasit, by = c("kommunenr", "aar"))

stopifnot(
  "Sammenligningen med SSB mangler rader" =
    nrow(sammenlignet) == sum(neet_kommuner$gruppe == "Innvandrere"),
  "Tallene er ikke like SSBs egen sammenslåing. Sjekk kommunekobling.csv" =
    all(sammenlignet$bosatte == sammenlignet$ssb_bosatte,
        sammenlignet$neet == sammenlignet$ssb_neet)
)

# c) Fylkessummene er like SSBs egne fylkestall. Dagens fylker finnes fra 2024.
#    Små avvik er ventet fordi SSB runder av små tall i kommunene.
fylkesfasit <- ApiData12(
  13556,
  Region = c("33", "39", "40"),
  Kjonn = "0",
  Alder = "15-29",
  HovArbStyrkStatus = c("TOT3", "NEET"),
  ContentsCode = "Bosatte",
  Tid = TRUE
) |>
  transmute(fylke = region, aar = as.integer(Tid),
            status = if_else(HovArbStyrkStatus == "TOT3", "ssb_bosatte", "ssb_neet"), value) |>
  pivot_wider(names_from = status, values_from = value) |>
  filter(aar >= 2024) |>
  left_join(filter(neet_fylker, kjonn == "Begge kjønn", alder == "15-29 år"),
            by = c("fylke", "aar"))

stopifnot(
  "Mangler fylkestall å sammenligne med" = nrow(fylkesfasit) >= 6,
  "Fylkesandelene avviker mer enn 0,1 prosentpoeng fra SSB" =
    all(abs(100 * fylkesfasit$ssb_neet / fylkesfasit$ssb_bosatte -
              100 * fylkesfasit$neet / fylkesfasit$bosatte) < 0.1)
)

# 5. Kommunegrenser -------------------------------------------------------

kart_grenser <- csmaps::nor_municip_map_b2024_default_sf |>
  mutate(kommunenr = str_extract(location_code, "\\d{4}")) |>
  filter(kommunenr %in% kobling$kommunenr) |>
  left_join(distinct(kobling, kommunenr, kommune, fylke), by = "kommunenr") |>
  select(kommunenr, kommune, fylke) |>
  st_transform(4326) |>
  st_make_valid()

stopifnot("Kartet skal ha 41 kommuner" = nrow(kart_grenser) == 41)

# 6. Lagre ----------------------------------------------------------------

write_csv(neet_kommuner, here::here("data/neet_kommuner.csv"))
write_csv(neet_fylker, here::here("data/neet_fylker.csv"))
saveRDS(kart_grenser, here::here("data/kart_grenser.rds"))

message("Ferdig. Tall for ", min(neet_kommuner$aar), "-", max(neet_kommuner$aar),
        ", ", nrow(neet_kommuner), " rader. Alle kontroller er bestått.")
