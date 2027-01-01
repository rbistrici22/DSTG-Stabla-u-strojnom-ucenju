# Provjera ručnog izračuna jednog grananja na šest proizvoda (teorija, Faza 2)
library(tidyverse)
library(rpart)

barkodovi <- c(
  "3850354002413", "3856020213862", "3850104050565",
  "3850108077582", "3850116066219", "3856020259914"
)
primjer <- read_csv(
  "podaci/proizvodi_ocisceno.csv",
  col_types = cols(barkod = col_character())
) |>
  filter(barkod %in% barkodovi) |>
  arrange(match(barkod, barkodovi)) |>
  select(naziv, marka, nova4, broj_sastojaka, ugljikohidrati, seceri)
print(primjer)

gini <- function(y) 1 - sum(prop.table(table(y))^2)
entropija <- function(y) {
  p <- prop.table(table(y))
  p <- p[p > 0]
  -sum(p * log2(p))
}
rss <- function(y) sum((y - mean(y))^2)

grananja <- function(x, y, mjera, ponderirano) {
  v <- sort(unique(x))
  pragovi <- (head(v, -1) + tail(v, -1)) / 2
  map(pragovi, \(s) {
    l <- y[x <= s]
    d <- y[x > s]
    w <- if (ponderirano) c(length(l), length(d)) / length(y) else c(1, 1)
    tibble(
      prag = s, lijevo = length(l), desno = length(d),
      mjera_lijevo = mjera(l), mjera_desno = mjera(d),
      poslije = w[1] * mjera(l) + w[2] * mjera(d), smanjenje = mjera(y) - poslije
    )
  }) |>
    list_rbind()
}

cat("\nGini, šećeri\n")
print(grananja(primjer$seceri, primjer$nova4, gini, TRUE))
cat("\nGini, broj sastojaka\n")
print(grananja(primjer$broj_sastojaka, primjer$nova4, gini, TRUE))
cat("\nEntropija, broj sastojaka\n")
print(grananja(primjer$broj_sastojaka, primjer$nova4, entropija, TRUE))
cat("\nRSS šećera, ugljikohidrati; prije grananja:", rss(primjer$seceri), "\n")
print(grananja(primjer$ugljikohidrati, primjer$seceri, rss, FALSE))

postavke <- rpart.control(minsplit = 2, minbucket = 1, maxdepth = 1, cp = 0)
print(rpart(nova4 ~ seceri + broj_sastojaka, primjer, method = "class", control = postavke))
print(rpart(seceri ~ ugljikohidrati, primjer, method = "anova", control = postavke))
