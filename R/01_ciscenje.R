library(tidyverse)
library(rsample)

prebroji_sastojke <- function(tekst) {
  napomena <- paste(
    "može sadrž", "moze sadrz", "may contain", "kann spuren",
    "kann .{0,40}enthalten", "peut contenir", "traces", "tragove",
    "puede contener", "può contenere",
    sep = "|"
  )
  naslovi <- c(
    "sastojci", "sastav", "ingredients", "zutaten", "ingrédients",
    "ingredientes", "ingredienti", "sestavine", "složení", "összetevők",
    "od", "min", "najmanje"
  )

  tekst <- tekst |>
    str_to_lower() |>
    str_replace_all("(\\d)\\s*,\\s*(\\d)", "\\1.\\2")
  pocetak <- str_locate(tekst, napomena)[, "start"]
  tekst <- if_else(
    !is.na(pocetak) & pocetak > 16,
    str_sub(tekst, 1, pocetak - 1),
    tekst
  )

  tekst |>
    str_split("[,;•·()\\[\\]{}:]|\\.\\s") |>
    map_int(\(dijelovi) {
      dijelovi <- dijelovi |>
        str_replace_all("[\\d.%\\s*_\"'\\-–<>/]+", " ") |>
        str_trim()
      sum(str_count(dijelovi, "\\p{L}") >= 2 & !dijelovi %in% naslovi)
    })
}

sirovo <- read_tsv(
  "podaci/open_food_facts_hrvatska_2026-12-28.tsv",
  quote = "",
  col_types = cols(code = col_character())
)

proizvodi <- sirovo |>
  distinct(code, .keep_all = TRUE) |>
  transmute(
    barkod = code,
    naziv = product_name,
    marka = brands |> str_split_i(",", 1) |> str_squish() |> str_to_lower(),
    kategorija = replace_na(pnns_groups_1, "unknown"),
    nova_skupina = nova_group,
    nova4 = factor(if_else(nova_group == 4, "da", "ne"), levels = c("da", "ne")),
    energija_kcal = `energy-kcal_100g`,
    masti = fat_100g,
    zasicene_masti = `saturated-fat_100g`,
    ugljikohidrati = carbohydrates_100g,
    seceri = sugars_100g,
    bjelancevine = proteins_100g,
    sol = salt_100g,
    broj_sastojaka = prebroji_sastojke(replace_na(ingredients_text, ""))
  )

s_oznakom <- proizvodi |>
  filter(!is.na(nova_skupina), broj_sastojaka > 0)

potpuni <- s_oznakom |>
  drop_na(energija_kcal:sol)

moguci <- potpuni |>
  filter(
    between(energija_kcal, 0, 900),
    if_all(masti:sol, \(x) between(x, 0, 100)),
    masti + ugljikohidrati + bjelancevine <= 105,
    zasicene_masti <= masti + 0.5,
    seceri <= ugljikohidrati + 0.5
  )

ocisceno <- moguci |>
  distinct(pick(energija_kcal:broj_sastojaka), .keep_all = TRUE)

koraci <- tibble(
  korak = c(
    "Različiti proizvodi označeni za Hrvatsku",
    "Imaju NOVA skupinu i sastojke",
    "Imaju svih sedam nutritivnih vrijednosti",
    "Imaju moguće vrijednosti",
    "Bez ponovljenih zapisa"
  ),
  ostalo = c(
    nrow(proizvodi), nrow(s_oznakom), nrow(potpuni), nrow(moguci), nrow(ocisceno)
  )
) |>
  mutate(izbaceno = lag(ostalo, default = first(ostalo)) - ostalo)

set.seed(2026)
podjela_klasifikacija <- initial_split(ocisceno, prop = 0.75, strata = nova4)

set.seed(2026)
podjela_regresija <- initial_split(ocisceno, prop = 0.75, strata = seceri)

write_csv(koraci, "podaci/koraci_ciscenja.csv")
write_csv(ocisceno, "podaci/proizvodi_ocisceno.csv")
saveRDS(podjela_klasifikacija, "podaci/podjela_klasifikacija.rds")
saveRDS(podjela_regresija, "podaci/podjela_regresija.rds")

print(koraci)
print(podjela_klasifikacija)
print(podjela_regresija)
