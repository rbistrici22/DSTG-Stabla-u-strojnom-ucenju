library(tidyverse)
library(workflows)
library(parsnip)
library(recipes)
library(rsample)
library(baguette)
library(DALEX)
library(DALEXtra)
library(Boruta)

podjela <- readRDS("podaci/podjela_klasifikacija.rds")
podjela$data <- podjela$data |> mutate(kategorija = factor(kategorija))
trening <- training(podjela)
test <- testing(podjela)

mapa_modela <- "modeli/klasifikacija"
mapa_slika <- "slike/vaznost"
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
nazivi_kategorija <- c(
  "Sugary snacks" = "Slatki proizvodi i grickalice", "Composite foods" = "Gotova jela",
  "Beverages" = "Pića", "unknown" = "Bez kategorije",
  "Milk and dairy products" = "Mlijeko i mliječni proizvodi",
  "Fish Meat Eggs" = "Riba, meso i jaja", "Cereals and potatoes" = "Žitarice i krumpir",
  "Salty snacks" = "Slane grickalice", "Fat and sauces" = "Masti i umaci",
  "Alcoholic beverages" = "Alkoholna pića", "Fruits and vegetables" = "Voće i povrće",
  "Baby foods" = "Dječja hrana"
)
boje <- c(
  "Stablo odlučivanja" = "#666666", "Bagging" = "#257de0",
  "Slučajna šuma" = "#f47230", "Boosting" = "#00b894"
)
prediktori <- list(
  tablica = names(nazivi_prediktora)[1:7],
  prosireno = names(nazivi_prediktora)
)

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
uredi_skup <- function(x) factor(nazivi_skupova[x], levels = nazivi_skupova)
uredi_model <- function(x) factor(nazivi_modela[x], levels = nazivi_modela)
poredaj_u_skupu <- function(naziv, skup, x, ...) {
  fct_reorder(str_c(naziv, "___", skup), x, ...)
}
makni_skup <- function(x) str_remove(x, "___.*")

ucitaj_model <- function(model, skup) {
  readRDS(str_glue("{mapa_modela}/model_{model}_{skup}.rds"))
}

istreniraj_sumu <- function(skup, ...) {
  radni_tok <- readRDS(str_glue("{mapa_modela}/radni_tok_suma_{skup}.rds"))
  specifikacija <- extract_spec_parsnip(radni_tok) |>
    set_engine("ranger", respect.unordered.factors = "order", ...)
  set.seed(2026)
  radni_tok |>
    update_model(specifikacija) |>
    fit(data = trening) |>
    extract_fit_engine()
}

xgboost_mjere <- map(set_names(names(prediktori)), \(skup) {
  xgboost::xgb.importance(model = extract_fit_engine(ucitaj_model("boosting", skup))) |>
    as_tibble() |>
    mutate(prediktor = str_replace(Feature, "^kategorija_.*", "kategorija")) |>
    summarise(across(c(Gain, Cover, Frequency), sum), .by = prediktor)
}) |>
  list_rbind(names_to = "skup")

iz_modela <- expand_grid(skup = names(prediktori), model = names(nazivi_modela)) |>
  mutate(vaznost = map2(skup, model, \(s, m) {
    vrijednosti <- switch(
      m,
      stablo = extract_fit_engine(ucitaj_model(m, s))$variable.importance,
      bagging = deframe(select(extract_fit_engine(ucitaj_model(m, s))$imp, term, value)),
      suma = istreniraj_sumu(s, importance = "impurity")$variable.importance,
      boosting = deframe(select(filter(xgboost_mjere, skup == s), prediktor, Gain))
    )
    tibble(
      prediktor = prediktori[[s]],
      vrijednost = replace_na(unname(vrijednosti[prediktori[[s]]]), 0)
    )
  })) |>
  unnest(vaznost) |>
  mutate(
    mjera = if_else(model == "boosting", "gain", "smanjenje Ginija"),
    udio = vrijednost / sum(vrijednost),
    .by = c(skup, model)
  )

iz_modela |>
  transmute(
    skup = uredi_skup(skup), model = uredi_model(model), prediktor, mjera, vrijednost, udio
  ) |>
  arrange(skup, model, desc(udio)) |>
  zaokruzi() |>
  write_csv("rezultati/vaznost_klasifikacija_model.csv")
xgboost_mjere |>
  transmute(
    skup = uredi_skup(skup), prediktor,
    gain = Gain, cover = Cover, frequency = Frequency
  ) |>
  arrange(skup, desc(gain)) |>
  zaokruzi() |>
  write_csv("rezultati/vaznost_klasifikacija_xgboost.csv")

graf_model <- iz_modela |>
  mutate(prediktor = fct_reorder(nazivi_prediktora[prediktor], udio)) |>
  ggplot(aes(udio, prediktor, fill = uredi_model(model))) +
  geom_col(position = position_dodge2(reverse = TRUE), width = 0.75) +
  facet_wrap(vars(uredi_skup(skup))) +
  scale_fill_manual(values = boje) +
  scale_x_continuous(labels = scales::label_percent(suffix = " %")) +
  labs(
    title = "Važnost prediktora iz samih modela",
    subtitle = "Udio u ukupnom smanjenju Ginija, kod boostinga udio u ukupnom gainu",
    x = "Udio u ukupnoj važnosti", y = NULL, fill = NULL
  )
spremi(graf_model, "klasifikacija_model.png", 10, 6)

graf_xgboost <- xgboost_mjere |>
  mutate(prediktor = poredaj_u_skupu(nazivi_prediktora[prediktor], skup, Gain)) |>
  pivot_longer(c(Gain, Cover, Frequency), names_to = "mjera", values_to = "udio") |>
  mutate(mjera = fct_inorder(mjera)) |>
  ggplot(aes(udio, prediktor)) +
  geom_col(fill = boje[["Boosting"]], width = 0.7) +
  facet_grid(
    vars(uredi_skup(skup)), vars(mjera),
    scales = "free_y", space = "free_y",
    labeller = labeller(.rows = label_wrap_gen(16))
  ) +
  scale_y_discrete(labels = makni_skup) +
  scale_x_continuous(labels = scales::label_percent(suffix = " %")) +
  labs(
    title = "Boosting: tri mjere važnosti iz xgboosta",
    subtitle = "Gain: koliko grananja smanjuju pogrešku. Cover: koliko proizvoda zahvaćaju. Frequency: koliko ih je.",
    x = "Udio", y = NULL
  ) +
  theme(panel.spacing = unit(1.2, "lines"), strip.text.y = element_text(angle = 0))
spremi(graf_xgboost, "klasifikacija_xgboost.png", 10, 6)

vjerojatnost_nova4 <- function(model, podaci) {
  predict(model, podaci, type = "prob")$.pred_da
}
skupine_masti <- list(
  masti = "masti", zasicene_masti = "zasicene_masti",
  zajedno = c("masti", "zasicene_masti")
)
masti <- expand_grid(skup = names(prediktori), model = names(nazivi_modela)) |>
  mutate(pad = map2(skup, model, \(s, m) {
    objasnjenje <- explain_tidymodels(
      ucitaj_model(m, s),
      data = as.data.frame(test[prediktori[[s]]]),
      y = as.integer(test$nova4 == "da"),
      predict_function = vjerojatnost_nova4,
      label = nazivi_modela[[m]],
      type = "classification",
      verbose = FALSE
    )
    set.seed(2026)
    model_parts(
      objasnjenje,
      loss_function = loss_one_minus_auc,
      variable_groups = skupine_masti, B = 20, N = NULL
    ) |>
      as_tibble() |>
      filter(permutation > 0) |>
      mutate(pad = dropout_loss - dropout_loss[variable == "_full_model_"], .by = permutation) |>
      filter(!str_starts(variable, "_")) |>
      summarise(pad_auc = mean(pad), sd = sd(pad), .by = variable)
  })) |>
  unnest(pad)

masti |>
  transmute(
    skup = uredi_skup(skup), model = uredi_model(model),
    permutirano = variable, pad_auc, sd
  ) |>
  arrange(skup, model, permutirano) |>
  zaokruzi() |>
  write_csv("rezultati/vaznost_klasifikacija_masti.csv")

graf_masti <- masti |>
  mutate(
    variable = factor(
      variable,
      levels = names(skupine_masti),
      labels = c("Samo masti", "Samo zasićene masti", "Obje zajedno")
    )
  ) |>
  ggplot(aes(pad_auc, fct_rev(uredi_model(model)), fill = variable)) +
  geom_col(position = position_dodge2(reverse = TRUE), width = 0.75) +
  facet_wrap(vars(uredi_skup(skup))) +
  scale_fill_manual(values = c("#9dc8f7", "#257de0", "#123f78")) +
  labs(
    title = "Masti i zasićene masti: zasebno i zajedno",
    subtitle = "Prosječni pad ROC AUC na testu kad se vrijednosti ispremiješaju (20 ponavljanja)",
    x = "Pad ROC AUC", y = NULL, fill = NULL
  )
spremi(graf_masti, "klasifikacija_masti.png", 10, 4.5)

lokalna <- map(set_names(names(prediktori)), \(skup) {
  suma <- istreniraj_sumu(
    skup,
    importance = "permutation", local.importance = TRUE, keep.inbag = TRUE
  )
  izvan_uzorka <- rowSums(do.call(cbind, suma$inbag.counts) == 0)
  as_tibble(suma$variable.importance.local * suma$num.trees / izvan_uzorka) |>
    mutate(kategorija_proizvoda = as.character(trening$kategorija)) |>
    pivot_longer(-kategorija_proizvoda, names_to = "prediktor", values_to = "vaznost")
}) |>
  list_rbind(names_to = "skup")

lokalna_kategorije <- lokalna |>
  summarise(
    broj = n(), prosjek = mean(vaznost), udio_negativnih = mean(vaznost < 0),
    .by = c(skup, kategorija_proizvoda, prediktor)
  )
lokalna_kategorije |>
  mutate(
    skup = uredi_skup(skup),
    kategorija_proizvoda = nazivi_kategorija[kategorija_proizvoda]
  ) |>
  arrange(skup, kategorija_proizvoda, desc(prosjek)) |>
  zaokruzi() |>
  write_csv("rezultati/vaznost_klasifikacija_lokalna.csv")

nacrtaj_lokalnu <- function(trazeni) {
  podaci <- lokalna_kategorije |>
    filter(skup == trazeni, broj >= 20) |>
    mutate(
      kategorija_proizvoda = fct_rev(
        str_glue("{nazivi_kategorija[kategorija_proizvoda]} (n = {broj})")
      ),
      prediktor = factor(nazivi_prediktora[prediktor], levels = nazivi_prediktora)
    )
  ggplot(podaci, aes(prediktor, kategorija_proizvoda, fill = prosjek)) +
    geom_tile(colour = "#ffffff", linewidth = 1) +
    geom_text(
      aes(
        label = scales::number(prosjek, 0.01, decimal.mark = ","),
        colour = prosjek > 0.7 * max(prosjek)
      ),
      size = 3.4
    ) +
    scale_x_discrete(position = "top", labels = scales::label_wrap(12)) +
    scale_fill_gradient(
      low = "#eef5fd", high = "#1b64be", limits = c(0, NA), oob = scales::squish
    ) +
    scale_colour_manual(values = c(`TRUE` = "#ffffff", `FALSE` = "#191919")) +
    labs(
      title = "Lokalna važnost u slučajnoj šumi po kategorijama",
      subtitle = str_glue(
        "{nazivi_skupova[trazeni]}. Broj pokazuje koliko prosječno naraste ",
        "kvadrat pogreške kad se prediktor ispremiješa."
      ),
      x = NULL, y = NULL
    ) +
    theme(legend.position = "none", panel.grid.major = element_blank())
}
spremi(nacrtaj_lokalnu("tablica"), "klasifikacija_lokalna_tablica.png", 10, 5.5)
spremi(nacrtaj_lokalnu("prosireno"), "klasifikacija_lokalna_prosireno.png", 11, 5.5)

boruta <- map(prediktori, \(p) {
  set.seed(2026)
  Boruta(
    as.data.frame(trening[p]), trening$nova4,
    maxRuns = 200, getImp = getImpRfZ,
    respect.unordered.factors = "order", num.threads = 4
  )
})
nazivi_odluka <- c(
  Confirmed = "Potvrđen", Tentative = "Neodlučen", Rejected = "Odbijen"
)
boruta_odluke <- map(boruta, \(x) {
  attStats(x) |>
    as_tibble(rownames = "prediktor") |>
    transmute(
      prediktor,
      odluka = unname(nazivi_odluka[as.character(decision)]),
      prosjek = meanImp, medijan = medianImp, najmanje = minImp, najvise = maxImp,
      najjaca_kopija = max(x$ImpHistory[, "shadowMax"]),
      broj_prolaza = nrow(x$ImpHistory)
    )
}) |>
  list_rbind(names_to = "skup")
boruta_odluke |>
  mutate(skup = uredi_skup(skup)) |>
  arrange(skup, desc(prosjek)) |>
  zaokruzi() |>
  write_csv("rezultati/vaznost_klasifikacija_boruta.csv")

nazivi_kopija <- c(
  shadowMax = "Najjača kopija", shadowMean = "Prosjek kopija", shadowMin = "Najslabija kopija"
)
graf_boruta <- map(boruta, \(x) as_tibble(x$ImpHistory)) |>
  map(\(x) pivot_longer(x, everything(), names_to = "prediktor", values_to = "vaznost")) |>
  list_rbind(names_to = "skup") |>
  filter(is.finite(vaznost)) |>
  left_join(select(boruta_odluke, skup, prediktor, odluka), by = join_by(skup, prediktor)) |>
  mutate(
    odluka = factor(
      replace_na(odluka, "Ispremiješana kopija"),
      levels = c(nazivi_odluka, "Ispremiješana kopija")
    ),
    prediktor = poredaj_u_skupu(
      c(nazivi_prediktora, nazivi_kopija)[prediktor], skup, vaznost
    )
  ) |>
  ggplot(aes(vaznost, prediktor, fill = odluka)) +
  geom_boxplot(colour = "#191919", linewidth = 0.35, outlier.size = 0.8, width = 0.65) +
  facet_wrap(vars(uredi_skup(skup)), scales = "free") +
  scale_y_discrete(labels = makni_skup) +
  scale_fill_manual(values = c(
    "Potvrđen" = "#257de0", "Neodlučen" = "#f5c542",
    "Odbijen" = "#f47230", "Ispremiješana kopija" = "#c9c9c9"
  )) +
  labs(
    title = "Boruta: je li prediktor važniji od slučajnosti",
    subtitle = "Potvrđen je prediktor koji je dosljedno važniji od najjače ispremiješane kopije",
    x = "Važnost (Z-vrijednost permutacijske važnosti)", y = NULL, fill = NULL
  ) +
  theme(panel.spacing = unit(1.5, "lines"))
spremi(graf_boruta, "klasifikacija_boruta.png", 10, 5.5)

permutacijska <- read_csv(
  "rezultati/dalex_klasifikacija_vaznost.csv",
  show_col_types = FALSE
) |>
  filter(model == nazivi_modela[["suma"]]) |>
  transmute(skup = names(nazivi_skupova)[match(skup, nazivi_skupova)], prediktor, pad_auc)

usporedba <- iz_modela |>
  filter(model == "suma") |>
  select(skup, prediktor, gini_udio = udio) |>
  left_join(permutacijska, by = join_by(skup, prediktor)) |>
  left_join(
    select(boruta_odluke, skup, prediktor, boruta_z = prosjek, boruta_odluka = odluka),
    by = join_by(skup, prediktor)
  ) |>
  mutate(
    poredak_gini = min_rank(desc(gini_udio)),
    poredak_permutacija = min_rank(desc(pad_auc)),
    poredak_boruta = min_rank(desc(boruta_z)),
    .by = skup
  ) |>
  mutate(prosjecni_poredak = (poredak_gini + poredak_permutacija + poredak_boruta) / 3) |>
  arrange(desc(skup), prosjecni_poredak)
usporedba |>
  mutate(skup = uredi_skup(skup)) |>
  zaokruzi() |>
  write_csv("rezultati/vaznost_klasifikacija_usporedba.csv")

graf_usporedba <- usporedba |>
  pivot_longer(starts_with("poredak_"), names_to = "pristup", values_to = "poredak") |>
  mutate(
    pristup = factor(
      pristup,
      levels = c("poredak_gini", "poredak_permutacija", "poredak_boruta"),
      labels = c("Smanjenje Ginija", "Permutacijska", "Boruta")
    ),
    prediktor = poredaj_u_skupu(
      nazivi_prediktora[prediktor], skup, prosjecni_poredak, .desc = TRUE
    )
  ) |>
  ggplot(aes(pristup, prediktor, fill = poredak)) +
  geom_tile(colour = "#ffffff", linewidth = 1) +
  geom_text(aes(label = poredak, colour = poredak <= 3), size = 4) +
  facet_wrap(vars(uredi_skup(skup)), scales = "free_y") +
  scale_y_discrete(labels = makni_skup) +
  scale_fill_gradient(low = "#1b64be", high = "#eef5fd") +
  scale_colour_manual(values = c(`TRUE` = "#ffffff", `FALSE` = "#191919")) +
  labs(
    title = "Poredak prediktora prema tri pristupa",
    subtitle = "Slučajna šuma, 1 je najvažniji prediktor",
    x = NULL, y = NULL
  ) +
  theme(legend.position = "none", panel.grid.major = element_blank())
spremi(graf_usporedba, "klasifikacija_usporedba.png", 10, 4.8)

print(usporedba, width = Inf)
print(boruta_odluke, width = Inf)
print(
  pivot_wider(select(masti, skup, model, variable, pad_auc), names_from = variable, values_from = pad_auc),
  width = Inf
)
