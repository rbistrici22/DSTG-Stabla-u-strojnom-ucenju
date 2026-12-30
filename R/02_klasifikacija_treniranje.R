library(tidyverse)
library(tidymodels)
library(baguette)

tidymodels_prefer()

podjela <- readRDS("podaci/podjela_klasifikacija.rds")
podjela$data <- podjela$data |> mutate(kategorija = factor(kategorija))
trening <- training(podjela)

tablica <- c(
  "energija_kcal", "masti", "zasicene_masti", "ugljikohidrati",
  "seceri", "bjelancevine", "sol"
)
skupovi <- list(
  tablica = tablica,
  prosireno = c(tablica, "broj_sastojaka", "kategorija")
)

modeli <- list(
  stablo = decision_tree(
    tree_depth = tune(), min_n = tune(), cost_complexity = tune()
  ) |>
    set_engine("rpart") |>
    set_mode("classification"),
  bagging = bag_tree(
    tree_depth = tune(), min_n = tune(), cost_complexity = tune()
  ) |>
    set_engine("rpart", times = 50) |>
    set_mode("classification"),
  suma = rand_forest(mtry = tune(), trees = 500, min_n = tune()) |>
    set_engine("ranger", respect.unordered.factors = "order") |>
    set_mode("classification"),
  boosting = boost_tree(
    trees = tune(), tree_depth = tune(), learn_rate = tune(), min_n = tune()
  ) |>
    set_engine("xgboost") |>
    set_mode("classification")
)

broj_kombinacija <- c(stablo = 100, bagging = 20, suma = 30, boosting = 30)

napravi_recept <- function(model, skup) {
  recept <- recipe(reformulate(skupovi[[skup]], "nova4"), data = trening)
  if (model == "boosting") {
    recept <- recept |> step_dummy(all_nominal_predictors(), one_hot = TRUE)
  }
  recept
}

napravi_mrezu <- function(model, skup) {
  parametri <- switch(
    model,
    stablo = parameters(tree_depth(), min_n(), cost_complexity()),
    bagging = parameters(tree_depth(), min_n(), cost_complexity()),
    suma = parameters(mtry(c(1, length(skupovi[[skup]]))), min_n()),
    boosting = parameters(
      trees(c(100, 1000)), tree_depth(c(1, 8)),
      learn_rate(c(-2.5, -0.5)), min_n(c(2, 20))
    )
  )
  grid_space_filling(
    parametri,
    size = broj_kombinacija[[model]],
    type = "latin_hypercube"
  )
}

metrike <- metric_set(roc_auc, accuracy, precision, recall, spec, f_meas, kap)

set.seed(2026)
foldovi <- vfold_cv(trening, v = 10, strata = nova4)

zadaci <- expand_grid(skup = names(skupovi), model = names(modeli)) |>
  mutate(oznaka = str_c(model, "_", skup))
trazeni <- commandArgs(trailingOnly = TRUE)
if (length(trazeni) > 0) {
  zadaci <- zadaci |> filter(oznaka %in% trazeni)
}

dir.create("modeli/klasifikacija", recursive = TRUE, showWarnings = FALSE)
mirai::daemons(8)

pwalk(zadaci, \(skup, model, oznaka) {
  pocetak <- Sys.time()
  radni_tok <- workflow(napravi_recept(model, skup), modeli[[model]])

  set.seed(2026)
  mreza <- napravi_mrezu(model, skup)
  set.seed(2026)
  podesavanje <- tune_grid(
    radni_tok,
    resamples = foldovi,
    grid = mreza,
    metrics = metrike
  )

  najbolji <- select_best(podesavanje, metric = "roc_auc")
  saveRDS(podesavanje, str_glue("modeli/klasifikacija/podesavanje_{oznaka}.rds"))
  saveRDS(
    finalize_workflow(radni_tok, najbolji),
    str_glue("modeli/klasifikacija/radni_tok_{oznaka}.rds")
  )

  auc <- show_best(podesavanje, metric = "roc_auc", n = 1)
  trajanje <- round(as.numeric(difftime(Sys.time(), pocetak, units = "secs")))
  cat(str_glue("{oznaka}: ROC AUC {round(auc$mean, 3)}, {trajanje} s"), "\n")
})

mirai::daemons(0)
