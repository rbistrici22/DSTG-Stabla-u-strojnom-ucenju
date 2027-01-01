library(tidyverse)
library(workflows)
library(parsnip)
library(recipes)
library(rsample)
library(baguette)
library(DALEX)
library(DALEXtra)

podjela <- readRDS("podaci/podjela_klasifikacija.rds")
podjela$data <- podjela$data |> mutate(kategorija = factor(kategorija))
test <- testing(podjela)

mapa_slika <- "slike/dalex"
dir.create("rezultati", showWarnings = FALSE)
dir.create(mapa_slika, recursive = TRUE, showWarnings = FALSE)

nazivi_modela <- c(
  stablo = "Stablo odlučivanja", bagging = "Bagging",
  suma = "Slučajna šuma", boosting = "Boosting"
)
nazivi_skupova <- c(
  tablica = "Samo nutritivna tablica",
  prosireno = "Tablica, broj sastojaka i kategorija"
)
nazivi_prediktora <- c(
  energija_kcal = "Energija (kcal)", masti = "Masti (g)",
  zasicene_masti = "Zasićene masti (g)", ugljikohidrati = "Ugljikohidrati (g)",
  seceri = "Šećeri (g)", bjelancevine = "Bjelančevine (g)", sol = "Sol (g)",
  broj_sastojaka = "Broj sastojaka", kategorija = "Kategorija"
)
boje <- c(
  "Stablo odlučivanja" = "#666666", "Bagging" = "#257de0",
  "Slučajna šuma" = "#f47230", "Boosting" = "#00b894"
)
tablica <- names(nazivi_prediktora)[1:7]
prediktori <- list(tablica = tablica, prosireno = names(nazivi_prediktora))

theme_set(
  theme_minimal(base_size = 12) +
    theme(
      text = element_text(colour = "#191919"),
      axis.text = element_text(colour = "#666666"),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(colour = "#e6e6e6", linewidth = 0.3),
      plot.background = element_rect(fill = "#ffffff", colour = NA),
      plot.title = element_text(face = "bold"),
      plot.title.position = "plot",
      strip.text = element_text(face = "bold", hjust = 0),
      legend.position = "top",
      legend.justification = "left"
    )
)

spremi <- function(graf, ime, sirina = 9, visina = 5) {
  ggsave(file.path(mapa_slika, ime), graf, width = sirina, height = visina, dpi = 150)
}
zaokruzi <- function(x) mutate(x, across(where(is.numeric), \(y) round(y, 4)))

# DALEXtra bi za dva razreda vratio vjerojatnost drugog razreda ("ne"),
# zato izričito tražimo vjerojatnost razreda "da" (NOVA 4).
vjerojatnost_nova4 <- function(model, podaci) {
  predict(model, podaci, type = "prob")$.pred_da
}

zadaci <- expand_grid(skup = names(prediktori), model = names(nazivi_modela)) |>
  mutate(
    objasnjenje = map2(skup, model, \(s, m) {
      explain_tidymodels(
        readRDS(str_glue("modeli/klasifikacija/model_{m}_{s}.rds")),
        data = as.data.frame(test[prediktori[[s]]]),
        y = as.integer(test$nova4 == "da"),
        predict_function = vjerojatnost_nova4,
        label = nazivi_modela[[m]],
        type = "classification",
        verbose = FALSE
      )
    }),
    skup_naziv = factor(nazivi_skupova[skup], levels = nazivi_skupova),
    model_naziv = factor(nazivi_modela[model], levels = nazivi_modela)
  )

# 1. Raspodjela pogrešaka
ucinak <- zadaci |>
  mutate(perf = map(objasnjenje, model_performance)) |>
  mutate(
    ostaci = map(perf, \(x) tibble(pogreska = abs(x$residuals$diff))),
    auc = map_dbl(perf, \(x) x$measures$auc)
  )
ostaci <- ucinak |>
  select(skup_naziv, model_naziv, ostaci) |>
  unnest(ostaci)
ucinak |>
  mutate(
    srednja_pogreska = map_dbl(ostaci, \(x) mean(x$pogreska)),
    medijan_pogreske = map_dbl(ostaci, \(x) median(x$pogreska)),
    udio_velikih = map_dbl(ostaci, \(x) mean(x$pogreska > 0.5))
  ) |>
  select(skup = skup_naziv, model = model_naziv, auc, srednja_pogreska, medijan_pogreske, udio_velikih) |>
  zaokruzi() |>
  write_csv("rezultati/dalex_klasifikacija_pogreske.csv")

graf_pogreske <- ostaci |>
  ggplot(aes(pogreska, colour = model_naziv)) +
  geom_vline(xintercept = 0.5, colour = "#666666", linetype = "dashed", linewidth = 0.4) +
  stat_ecdf(aes(y = 1 - after_stat(y)), linewidth = 0.8, pad = FALSE) +
  facet_wrap(vars(skup_naziv)) +
  scale_colour_manual(values = boje) +
  scale_y_continuous(labels = scales::label_percent(suffix = " %")) +
  labs(
    title = "Koliko proizvoda ima pogrešku veću od zadane",
    subtitle = "Desno od crtkane crte proizvod je svrstan u pogrešan razred",
    x = "Apsolutna pogreška vjerojatnosti", y = "Udio proizvoda", colour = NULL
  )
spremi(graf_pogreske, "klasifikacija_pogreske.png")

# 2. Važnost prediktora: koliko padne ROC AUC kad se prediktor ispremiješa
vaznost <- zadaci |>
  mutate(dijelovi = map(objasnjenje, \(x) {
    set.seed(2026)
    model_parts(x, loss_function = loss_one_minus_auc, B = 20, N = NULL) |>
      as_tibble() |>
      filter(permutation > 0) |>
      mutate(pad = dropout_loss - dropout_loss[variable == "_full_model_"], .by = permutation) |>
      filter(!str_starts(variable, "_")) |>
      summarise(pad_auc = mean(pad), sd = sd(pad), .by = variable)
  })) |>
  select(skup, model, skup_naziv, model_naziv, dijelovi) |>
  unnest(dijelovi)
vaznost |>
  select(skup = skup_naziv, model = model_naziv, prediktor = variable, pad_auc, sd) |>
  arrange(skup, model, desc(pad_auc)) |>
  zaokruzi() |>
  write_csv("rezultati/dalex_klasifikacija_vaznost.csv")

graf_vaznost <- vaznost |>
  mutate(variable = fct_reorder(nazivi_prediktora[variable], pad_auc)) |>
  ggplot(aes(pad_auc, variable, fill = model_naziv)) +
  geom_col(position = position_dodge2(reverse = TRUE), width = 0.75) +
  facet_wrap(vars(skup_naziv)) +
  scale_fill_manual(values = boje) +
  labs(
    title = "Važnost prediktora",
    subtitle = "Prosječni pad ROC AUC kad se vrijednosti prediktora ispremiješaju (20 ponavljanja)",
    x = "Pad ROC AUC", y = NULL, fill = NULL
  )
spremi(graf_vaznost, "klasifikacija_vaznost.png", 10, 6)

# 3. ALE profili
profili <- zadaci |>
  mutate(profil = map2(objasnjenje, skup, \(x, s) {
    set.seed(2026)
    model_profile(
      x,
      variables = setdiff(prediktori[[s]], "kategorija"),
      type = "accumulated", N = NULL
    )$agr_profiles |>
      as_tibble() |>
      select(prediktor = `_vname_`, x = `_x_`, y = `_yhat_`)
  })) |>
  select(skup, model, skup_naziv, model_naziv, profil) |>
  unnest(profil)
profili |>
  select(skup = skup_naziv, model = model_naziv, prediktor, x, y) |>
  zaokruzi() |>
  write_csv("rezultati/dalex_klasifikacija_ale.csv")

# Rijetke krajnje vrijednosti ne crtamo jer je ondje premalo proizvoda.
granice <- test |>
  summarise(across(all_of(setdiff(prediktori$prosireno, "kategorija")), \(x) quantile(x, 0.95))) |>
  pivot_longer(everything(), names_to = "prediktor", values_to = "granica")
nacrtaj_ale <- function(trazeni) {
  profili |>
    filter(skup == trazeni) |>
    left_join(granice, by = "prediktor") |>
    filter(x <= granica) |>
    mutate(prediktor = factor(nazivi_prediktora[prediktor], levels = nazivi_prediktora)) |>
    ggplot(aes(x, y, colour = model_naziv)) +
    geom_line(linewidth = 0.8) +
    facet_wrap(vars(prediktor), scales = "free_x", ncol = 4) +
    scale_colour_manual(values = boje) +
    labs(
      title = "ALE profili: kako predikcija ovisi o pojedinom prediktoru",
      subtitle = str_glue("{nazivi_skupova[trazeni]}, vrijednosti do 95. percentila"),
      x = NULL, y = "ALE vrijednost predikcije", colour = NULL
    )
}
spremi(nacrtaj_ale("prosireno"), "klasifikacija_ale_prosireno.png", 11, 6)
spremi(nacrtaj_ale("tablica"), "klasifikacija_ale_tablica.png", 11, 6)

# 4. Pojedini proizvodi, na najboljem modelu (slučajna šuma, prošireni skup)
suma <- zadaci |>
  filter(model == "suma", skup == "prosireno") |>
  pull(objasnjenje) |>
  pluck(1)
odabrani <- tribble(
  ~barkod, ~ime, ~opis,
  "3856020259914", "lino_lada", "Lino Lada Gold (Podravka)",
  "3856020249847", "oplant_oat", "O'Plant Oat (Podravka)"
)

mreza <- test[setdiff(prediktori$prosireno, "kategorija")] |>
  as.list() |>
  map(\(x) sort(unique(quantile(x, seq(0, 1, 0.01), names = FALSE))))
mreza$broj_sastojaka <- 1:40

doprinosi <- odabrani |>
  mutate(
    proizvod = map(barkod, \(x) as.data.frame(test[test$barkod == x, prediktori$prosireno])),
    stvarno = map_chr(barkod, \(x) as.character(test$nova4[test$barkod == x])),
    break_down = map(proizvod, \(x) as_tibble(predict_parts(suma, x, type = "break_down"))),
    shap = map(proizvod, \(x) {
      set.seed(2026)
      as_tibble(predict_parts(suma, x, type = "shap", B = 50))
    }),
    profil = map(proizvod, \(x) {
      as_tibble(predict_profile(
        suma, x,
        variables = setdiff(prediktori$prosireno, "kategorija"),
        variable_splits = mreza
      ))
    }),
    vjerojatnost = map_dbl(proizvod, \(x) vjerojatnost_nova4(suma$model, x)),
    naslov = str_glue(
      "{opis}: stvarno {if_else(stvarno == 'da', 'NOVA 4', 'nije NOVA 4')}, ",
      "predviđena vjerojatnost {scales::number(vjerojatnost, 0.01, decimal.mark = ',')}"
    )
  )

oznaci <- function(varijabla, proizvod) {
  vrijednost <- map_chr(varijabla, \(v) {
    x <- proizvod[[v]]
    if (is.numeric(x)) format(x, decimal.mark = ",", trim = TRUE) else as.character(x)
  })
  str_c(str_remove(nazivi_prediktora[varijabla], " \\(.*"), " = ", vrijednost)
}

doprinosi_dugo <- bind_rows(
  doprinosi |>
    select(ime, naslov, proizvod, d = break_down) |>
    mutate(metoda = "Break-down"),
  doprinosi |>
    select(ime, naslov, proizvod, d = shap) |>
    mutate(
      metoda = "SHAP",
      d = map(d, \(x) filter(x, B == 0))
    )
) |>
  mutate(d = map2(d, proizvod, \(x, p) {
    x |>
      filter(variable_name %in% names(nazivi_prediktora)) |>
      transmute(variable_name, oznaka = oznaci(variable_name, p), contribution)
  })) |>
  select(-proizvod) |>
  unnest(d)
doprinosi_dugo |>
  select(proizvod = ime, metoda, prediktor = variable_name, doprinos = contribution) |>
  zaokruzi() |>
  write_csv("rezultati/dalex_klasifikacija_proizvodi.csv")

prosjek <- mean(suma$y_hat)
walk2(doprinosi$ime, doprinosi$naslov, \(i, n) {
  graf <- doprinosi_dugo |>
    filter(ime == i) |>
    mutate(oznaka = fct_reorder(oznaka, abs(contribution))) |>
    ggplot(aes(contribution, oznaka, fill = contribution > 0)) +
    geom_vline(xintercept = 0, colour = "#666666", linewidth = 0.4) +
    geom_col(width = 0.7) +
    facet_wrap(vars(metoda)) +
    scale_fill_manual(
      values = c(`TRUE` = "#f47230", `FALSE` = "#257de0"),
      labels = c(`TRUE` = "prema NOVA 4", `FALSE` = "od NOVA 4")
    ) +
    labs(
      title = n,
      subtitle = str_glue(
        "Doprinosi u odnosu na prosječnu predikciju ({scales::number(prosjek, 0.01, decimal.mark = ',')})"
      ),
      x = "Doprinos vjerojatnosti", y = NULL, fill = NULL
    )
  spremi(graf, str_glue("klasifikacija_proizvod_{i}.png"), 10, 5)
})

izdvoji_krivulje <- function(profil) {
  profil |>
    select(`_vname_`, `_yhat_`, all_of(setdiff(prediktori$prosireno, "kategorija"))) |>
    pivot_longer(-c(`_vname_`, `_yhat_`), names_to = "prediktor", values_to = "x") |>
    filter(prediktor == `_vname_`) |>
    select(prediktor, x, y = `_yhat_`)
}
graf_profil <- doprinosi |>
  select(ime, opis, proizvod, profil) |>
  mutate(
    krivulja = map(profil, izdvoji_krivulje),
    tocka = map(proizvod, \(p) {
      p |>
        select(-kategorija) |>
        pivot_longer(everything(), names_to = "prediktor", values_to = "x") |>
        mutate(y = vjerojatnost_nova4(suma$model, p))
    })
  )
uredi_profil <- function(stupac) {
  graf_profil |>
    select(opis, podaci = all_of(stupac)) |>
    unnest(podaci) |>
    left_join(granice, by = "prediktor") |>
    filter(x <= granica | stupac == "tocka") |>
    mutate(prediktor = factor(nazivi_prediktora[prediktor], levels = nazivi_prediktora))
}
graf_cp <- ggplot(uredi_profil("krivulja"), aes(x, y, colour = opis)) +
  geom_line(linewidth = 0.8) +
  geom_point(data = uredi_profil("tocka"), size = 2.6) +
  facet_wrap(vars(prediktor), scales = "free_x", ncol = 4) +
  scale_colour_manual(values = c("#f47230", "#257de0")) +
  scale_y_continuous(limits = c(0, 1)) +
  labs(
    title = "Što bi bilo da se promijeni samo jedna vrijednost (ceteris paribus)",
    subtitle = "Točka je stvarna vrijednost proizvoda",
    x = NULL, y = "Vjerojatnost NOVA 4", colour = NULL
  )
spremi(graf_cp, "klasifikacija_ceteris_paribus.png", 11, 6)
