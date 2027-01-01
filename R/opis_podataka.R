library(tidyverse)

proizvodi <- read_csv(
  "podaci/proizvodi_ocisceno.csv",
  col_types = cols(barkod = col_character())
)
mapa_slika <- "slike/podaci"
dir.create(mapa_slika, recursive = TRUE, showWarnings = FALSE)
dir.create("rezultati", showWarnings = FALSE)

nazivi_kategorija <- c(
  "Sugary snacks" = "Slatki proizvodi i grickalice", "Composite foods" = "Gotova jela",
  "Beverages" = "Pića", "unknown" = "Bez kategorije",
  "Milk and dairy products" = "Mlijeko i mliječni proizvodi",
  "Fish Meat Eggs" = "Riba, meso i jaja", "Cereals and potatoes" = "Žitarice i krumpir",
  "Salty snacks" = "Slane grickalice", "Fat and sauces" = "Masti i umaci",
  "Alcoholic beverages" = "Alkoholna pića", "Fruits and vegetables" = "Voće i povrće",
  "Baby foods" = "Dječja hrana"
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
      legend.position = "none"
    )
)
spremi <- function(graf, ime, sirina = 9, visina = 5) {
  ggsave(file.path(mapa_slika, ime), graf, width = sirina, height = visina, dpi = 150)
}
postotak <- scales::label_percent(accuracy = 1, suffix = " %")

nova <- proizvodi |>
  count(nova_skupina) |>
  mutate(udio = n / sum(n), nova4 = nova_skupina == 4)
spremi(
  ggplot(nova, aes(factor(nova_skupina), n, fill = nova4)) +
    geom_col(width = 0.7) +
    geom_text(aes(label = str_glue("{n} ({postotak(udio)})")), vjust = -0.5, size = 4) +
    scale_fill_manual(values = c(`TRUE` = "#f47230", `FALSE` = "#9dc8f7")) +
    scale_y_continuous(expand = expansion(c(0, 0.1))) +
    labs(
      title = "Broj proizvoda po NOVA skupinama", x = "NOVA skupina", y = "Broj proizvoda"
    ),
  "nova_skupine.png", 7, 4.5
)

medijan <- median(proizvodi$seceri)
spremi(
  ggplot(proizvodi, aes(seceri)) +
    geom_histogram(binwidth = 2.5, boundary = 0, fill = "#257de0", colour = "#ffffff") +
    geom_vline(xintercept = medijan, linetype = "dashed", colour = "#191919") +
    annotate(
      "text", x = medijan + 1.5, y = Inf, vjust = 1.5, hjust = 0,
      label = str_glue("medijan {scales::number(medijan, 0.1, decimal.mark = ',')} g")
    ) +
    labs(
      title = "Raspodjela šećera", x = "Šećeri (g na 100 g)", y = "Broj proizvoda"
    ),
  "raspodjela_secera.png", 8, 4.5
)

po_kategoriji <- proizvodi |>
  mutate(kategorija = nazivi_kategorija[kategorija]) |>
  summarise(
    broj = n(), udio_nova4 = mean(nova4 == "da"),
    medijan_secera = median(seceri), medijan_sastojaka = median(broj_sastojaka),
    .by = kategorija
  ) |>
  arrange(desc(udio_nova4))
po_kategoriji |>
  mutate(across(where(is.numeric), \(x) round(x, 3))) |>
  write_csv("rezultati/opis_kategorije.csv")

graf_kategorije <- po_kategoriji |>
  filter(broj >= 20) |>
  mutate(kategorija = fct_reorder(str_glue("{kategorija} (n = {broj})"), udio_nova4)) |>
  select(kategorija, `Udio NOVA 4 (%)` = udio_nova4, `Medijan šećera (g na 100 g)` = medijan_secera) |>
  mutate(`Udio NOVA 4 (%)` = 100 * `Udio NOVA 4 (%)`) |>
  pivot_longer(-kategorija) |>
  mutate(name = fct_rev(name)) |>
  ggplot(aes(value, kategorija, fill = name)) +
  geom_col(width = 0.7) +
  geom_text(
    aes(label = scales::number(value, if_else(str_starts(name, "Udio"), 1, 0.1), decimal.mark = ",")),
    hjust = -0.2, size = 3.5
  ) +
  facet_wrap(vars(name), scales = "free_x") +
  scale_fill_manual(values = c("#f47230", "#257de0")) +
  scale_x_continuous(expand = expansion(c(0, 0.15))) +
  labs(title = "Razlike među kategorijama", x = NULL, y = NULL) +
  theme(panel.spacing = unit(1.8, "lines"))
spremi(graf_kategorije, "kategorije.png", 10, 5.5)

print(po_kategoriji)
