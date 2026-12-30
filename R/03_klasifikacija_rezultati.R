library(tidyverse)
library(tidymodels)
library(baguette)
library(rpart)
library(rpart.plot)

tidymodels_prefer()

podjela <- readRDS("podaci/podjela_klasifikacija.rds")
podjela$data <- podjela$data |> mutate(kategorija = factor(kategorija))
trening <- training(podjela)
test <- testing(podjela)

mapa_modela <- "modeli/klasifikacija"
mapa_slika <- "slike/klasifikacija"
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
boje <- c(
  "Stablo odlučivanja" = "#666666", "Bagging" = "#257de0",
  "Slučajna šuma" = "#f47230", "Boosting" = "#00b894"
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

uredi_nazive <- function(tablica) {
  tablica |>
    mutate(
      model = factor(nazivi_modela[model], levels = nazivi_modela),
      skup = factor(nazivi_skupova[skup], levels = nazivi_skupova)
    )
}

metrike <- metric_set(roc_auc, accuracy, precision, recall, spec, f_meas, kap)
izmjeri <- function(predikcije) {
  predikcije |>
    metrike(truth = nova4, estimate = .pred_class, .pred_da) |>
    select(metrika = .metric, vrijednost = .estimate)
}

rezultati <- expand_grid(
  skup = names(nazivi_skupova),
  model = names(nazivi_modela)
) |>
  mutate(
    oznaka = str_c(model, "_", skup),
    podesavanje = map(oznaka, \(x) {
      readRDS(str_glue("{mapa_modela}/podesavanje_{x}.rds"))
    }),
    radni_tok = map(oznaka, \(x) {
      readRDS(str_glue("{mapa_modela}/radni_tok_{x}.rds"))
    }),
    hiperparametri = map(podesavanje, \(x) select_best(x, metric = "roc_auc")),
    cv = map2(podesavanje, hiperparametri, \(x, y) {
      collect_metrics(x) |>
        semi_join(y, by = ".config") |>
        select(metrika = .metric, vrijednost = mean, std_pogreska = std_err)
    })
  )

najbolji <- rezultati |>
  select(skup, model, oznaka, radni_tok, cv) |>
  unnest(cv) |>
  filter(metrika == "roc_auc") |>
  slice_max(vrijednost, n = 1, by = skup, with_ties = FALSE)

trening_marke <- trening |> mutate(grupa = coalesce(marka, barkod))
set.seed(2026)
foldovi_marke <- group_vfold_cv(trening_marke, group = grupa, v = 10)

provjera_marki <- najbolji |>
  mutate(razdvojene_marke = map(radni_tok, \(x) {
    set.seed(2026)
    fit_resamples(x, foldovi_marke, metrics = metrike) |>
      collect_metrics() |>
      select(metrika = .metric, razdvojene_marke = mean, std_pogreska_marke = std_err)
  })) |>
  select(skup, model, razdvojene_marke) |>
  unnest(razdvojene_marke) |>
  left_join(
    rezultati |> select(skup, model, cv) |> unnest(cv),
    by = join_by(skup, model, metrika)
  ) |>
  select(
    skup, model, metrika,
    obicni_foldovi = vrijednost, std_pogreska, razdvojene_marke, std_pogreska_marke
  )

rezultati <- rezultati |>
  mutate(
    model_trening = map(radni_tok, \(x) {
      set.seed(2026)
      fit(x, data = trening)
    }),
    predikcije_trening = map(model_trening, \(x) augment(x, trening)),
    predikcije_test = map(model_trening, \(x) augment(x, test))
  )

walk2(rezultati$model_trening, rezultati$oznaka, \(x, y) {
  saveRDS(x, str_glue("{mapa_modela}/model_{y}.rds"))
})

pravilo <- tibble(prag = 1:40) |>
  mutate(tocnost = map_dbl(prag, \(x) {
    mean((trening$broj_sastojaka >= x) == (trening$nova4 == "da"))
  })) |>
  slice_max(tocnost, n = 1, with_ties = FALSE)

najcesci_razred <- function(podaci) {
  podaci |>
    mutate(
      .pred_class = factor("da", levels = c("da", "ne")),
      .pred_da = mean(trening$nova4 == "da")
    )
}
po_sastojcima <- function(podaci) {
  podaci |>
    mutate(
      .pred_class = factor(
        if_else(broj_sastojaka >= pravilo$prag, "da", "ne"),
        levels = c("da", "ne")
      ),
      .pred_da = broj_sastojaka
    )
}

procjene <- tibble(
  skup = "bez modela",
  model = c(
    "Uvijek NOVA 4",
    str_glue("Pravilo: barem {pravilo$prag} sastojaka")
  ),
  funkcija = list(najcesci_razred, po_sastojcima)
) |>
  mutate(
    trening = map(funkcija, \(f) izmjeri(f(trening))),
    test = map(funkcija, \(f) izmjeri(f(test)))
  ) |>
  select(-funkcija) |>
  pivot_longer(c(trening, test), names_to = "uzorak", values_to = "mjere") |>
  unnest(mjere)

mjere_modela <- rezultati |>
  transmute(
    skup, model,
    trening = map(predikcije_trening, izmjeri),
    cv = map(cv, \(x) select(x, metrika, vrijednost)),
    test = map(predikcije_test, izmjeri)
  ) |>
  pivot_longer(c(trening, cv, test), names_to = "uzorak", values_to = "mjere") |>
  unnest(mjere) |>
  uredi_nazive() |>
  mutate(across(c(skup, model), as.character))

tablica_rezultata <- bind_rows(mjere_modela, procjene) |>
  pivot_wider(names_from = metrika, values_from = vrijednost) |>
  select(
    skup, model, uzorak, accuracy, precision, recall,
    specificnost = spec, f1 = f_meas, kappa = kap, roc_auc
  )

cv_pogreske <- rezultati |>
  select(skup, model, cv) |>
  unnest(cv) |>
  uredi_nazive()

hiperparametri <- rezultati |>
  select(skup, model, hiperparametri) |>
  mutate(hiperparametri = map(hiperparametri, \(x) {
    x |>
      select(-.config) |>
      pivot_longer(everything(), names_to = "hiperparametar", values_to = "vrijednost")
  })) |>
  unnest(hiperparametri) |>
  uredi_nazive()

predikcije_test <- rezultati |>
  select(skup, model, predikcije_test) |>
  unnest(predikcije_test)

predikcije_test |>
  select(barkod, naziv, marka, nova4, skup, model, vjerojatnost_nova4 = .pred_da) |>
  pivot_wider(names_from = c(model, skup), values_from = vjerojatnost_nova4) |>
  mutate(across(where(is.numeric), \(x) round(x, 4))) |>
  write_csv("rezultati/klasifikacija_predikcije_test.csv")

pogodak <- rezultati |>
  transmute(oznaka, pogodak = map(predikcije_test, \(x) x$.pred_class == x$nova4)) |>
  deframe()
pogodak$pravilo <- po_sastojcima(test)$.pred_class == test$nova4

usporedi <- function(prvi, drugi) {
  samo_prvi <- sum(pogodak[[prvi]] & !pogodak[[drugi]])
  samo_drugi <- sum(!pogodak[[prvi]] & pogodak[[drugi]])
  tibble(
    prvi, drugi, samo_prvi_tocan = samo_prvi, samo_drugi_tocan = samo_drugi,
    razlika_tocnosti = (samo_prvi - samo_drugi) / nrow(test),
    p_mcnemar = binom.test(samo_prvi, samo_prvi + samo_drugi)$p.value
  )
}
najbolje_oznake <- set_names(najbolji$oznaka, najbolji$skup)
razlike <- bind_rows(
  rezultati |>
    filter(!oznaka %in% najbolje_oznake) |>
    transmute(prvi = najbolje_oznake[skup], drugi = oznaka),
  tibble(prvi = najbolje_oznake[["prosireno"]], drugi = najbolje_oznake[["tablica"]]),
  tibble(prvi = najbolje_oznake, drugi = "pravilo"),
  tibble(prvi = "stablo_prosireno", drugi = "pravilo")
) |>
  pmap(usporedi) |>
  list_rbind()

zaokruzi <- function(x) mutate(x, across(where(is.numeric), \(y) round(y, 4)))
write_csv(zaokruzi(tablica_rezultata), "rezultati/klasifikacija_metrike.csv")
write_csv(zaokruzi(cv_pogreske), "rezultati/klasifikacija_cv.csv")
write_csv(hiperparametri, "rezultati/klasifikacija_hiperparametri.csv")
write_csv(zaokruzi(razlike), "rezultati/klasifikacija_razlike.csv")
write_csv(
  provjera_marki |> uredi_nazive() |> zaokruzi(),
  "rezultati/klasifikacija_provjera_marki.csv"
)

pwalk(select(rezultati, podesavanje, model, skup, oznaka), \(podesavanje, model, skup, oznaka) {
  graf <- autoplot(podesavanje, metric = "roc_auc") +
    labs(
      title = str_glue("{nazivi_modela[model]}: podešavanje hiperparametara"),
      subtitle = nazivi_skupova[skup],
      y = "ROC AUC (10-struka cross-validacija)"
    )
  spremi(graf, str_glue("podesavanje_{oznaka}.png"))
})

skrati_stablo <- function(stablo, dubina = 3) {
  vrhovi <- as.numeric(rownames(stablo$frame))
  za_rezanje <- vrhovi[floor(log2(vrhovi)) == dubina & stablo$frame$var != "<leaf>"]
  if (length(za_rezanje) == 0) stablo else snip.rpart(stablo, toss = za_rezanje)
}

nacrtaj_stablo <- function(stablo, datoteka, ...) {
  png(file.path(mapa_slika, datoteka), width = 16, height = 9, units = "in", res = 150)
  rpart.plot(
    stablo,
    extra = 108, roundint = FALSE, faclen = 0, yes.text = "da", no.text = "ne",
    split.fun = \(x, labs, digits, varlen, faclen) {
      labs |> str_replace_all(",", ", ") |> str_wrap(38)
    },
    box.palette = list("#9dc8f7", "#f9b793"),
    ...
  )
  dev.off()
}

rezultati |>
  filter(model == "stablo") |>
  select(model_trening, skup) |>
  pwalk(\(model_trening, skup) {
    stablo <- extract_fit_engine(model_trening)
    nacrtaj_stablo(
      skrati_stablo(stablo), str_glue("stablo_{skup}.png"),
      digits = 3, cex = 1.05,
      main = "Prve tri razine stabla: razred, vjerojatnost tog razreda i udio proizvoda"
    )
    nacrtaj_stablo(stablo, str_glue("stablo_{skup}_cijelo.png"), digits = 2, tweak = 1.1)
  })

graf_roc <- predikcije_test |>
  uredi_nazive() |>
  group_by(skup, model) |>
  roc_curve(nova4, .pred_da) |>
  ggplot(aes(1 - specificity, sensitivity, colour = model)) +
  geom_abline(colour = "#666666", linetype = "dashed", linewidth = 0.4) +
  geom_path(linewidth = 0.8) +
  facet_wrap(vars(skup)) +
  coord_equal() +
  scale_colour_manual(values = boje) +
  labs(
    title = "ROC krivulje na testnom skupu",
    x = "1 - specifičnost", y = "Osjetljivost (recall)", colour = NULL
  )
spremi(graf_roc, "roc.png", 9, 5.6)

graf_gain <- predikcije_test |>
  uredi_nazive() |>
  group_by(skup, model) |>
  gain_curve(nova4, .pred_da) |>
  ggplot(aes(.percent_tested, .percent_found, colour = model)) +
  geom_abline(colour = "#666666", linetype = "dashed", linewidth = 0.4) +
  geom_path(linewidth = 0.8) +
  facet_wrap(vars(skup)) +
  coord_equal() +
  scale_colour_manual(values = boje) +
  labs(
    title = "Gain krivulje na testnom skupu",
    x = "Pregledano proizvoda (%)", y = "Pronađeno NOVA 4 proizvoda (%)", colour = NULL
  )
spremi(graf_gain, "gain.png", 9, 5.6)

nacrtaj_zabunu <- function(stupac, naslov) {
  rezultati |>
    select(skup, model, predikcije = all_of(stupac)) |>
    unnest(predikcije) |>
    count(skup, model, nova4, .pred_class) |>
    complete(nesting(skup, model), nova4, .pred_class, fill = list(n = 0)) |>
    mutate(udio = n / sum(n), .by = c(skup, model, nova4)) |>
    uredi_nazive() |>
    ggplot(aes(nova4, fct_rev(.pred_class), fill = udio)) +
    geom_tile(colour = "#ffffff", linewidth = 1) +
    geom_text(
      aes(label = str_glue("{n}\n{round(100 * udio)} %"), colour = udio > 0.55),
      size = 3.6, lineheight = 0.95
    ) +
    facet_grid(vars(skup), vars(model), labeller = labeller(skup = label_wrap_gen(22))) +
    scale_fill_gradient(low = "#eef5fd", high = "#1b64be", limits = c(0, 1)) +
    scale_colour_manual(values = c(`TRUE` = "#ffffff", `FALSE` = "#191919")) +
    coord_equal() +
    labs(
      title = naslov,
      subtitle = "Postotak je udio unutar stvarnog razreda",
      x = "Stvarno NOVA 4", y = "Predviđeno NOVA 4"
    ) +
    theme(legend.position = "none", panel.grid = element_blank())
}
spremi(
  nacrtaj_zabunu("predikcije_trening", "Matrica zabune na trening skupu"),
  "matrica_zabune_trening.png", 10, 5.8
)
spremi(
  nacrtaj_zabunu("predikcije_test", "Matrica zabune na testnom skupu"),
  "matrica_zabune_test.png", 10, 5.8
)

graf_prenaucenost <- mjere_modela |>
  filter(metrika == "accuracy") |>
  mutate(
    skup = factor(skup, levels = nazivi_skupova),
    model = factor(model, levels = rev(nazivi_modela)),
    uzorak = factor(
      uzorak,
      levels = c("trening", "cv", "test"),
      labels = c("Trening", "Cross-validacija", "Test")
    )
  ) |>
  ggplot(aes(vrijednost, model)) +
  geom_line(aes(group = model), colour = "#c9c9c9", linewidth = 0.8) +
  geom_point(aes(fill = uzorak), shape = 21, size = 4, colour = "#ffffff", stroke = 0.8) +
  facet_wrap(vars(skup)) +
  scale_fill_manual(values = c(
    "Trening" = "#666666", "Cross-validacija" = "#00b894", "Test" = "#257de0"
  )) +
  scale_x_continuous(
    labels = label_percent(suffix = " %"),
    breaks = c(0.8, 0.9, 1), limits = c(0.74, 1.01)
  ) +
  labs(
    title = "Točnost na treningu, u cross-validaciji i na testu",
    x = "Accuracy", y = NULL, fill = NULL
  ) +
  theme(panel.spacing = unit(1.5, "lines"))
spremi(graf_prenaucenost, "trening_i_test.png", 9, 4)

print(tablica_rezultata |> filter(uzorak == "test"), width = Inf)
print(provjera_marki, width = Inf)
print(razlike, width = Inf)
