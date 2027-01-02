# Što nam nutritivna tablica govori o proizvodu?

Projekt iz kolegija DSTG na temu **Stabla u strojnom učenju**. Na prehrambenim proizvodima koji se prodaju u Hrvatskoj uspoređujemo modele temeljene na stablima: stablo odlučivanja, bagging, slučajnu šumu i boosting.

| | Klasifikacija | Regresija |
|---|---|---|
| Pitanje | Je li proizvod ultraprerađen (NOVA 4)? | Koliko šećera ima na 100 g? |
| Metrike | accuracy, precision, recall, specifičnost, F1, kappa, ROC AUC | RMSE, MAE, R² |

Zadaci i napredak: [glavni issue](https://github.com/rbistrici22/DSTG-Stabla-u-strojnom-ucenju/issues/14)

## Podaci

Datoteka [`podaci/open_food_facts_hrvatska_2026-12-28.tsv`](podaci/open_food_facts_hrvatska_2026-12-28.tsv) sadrži proizvode koji su u bazi Open Food Facts označeni za Hrvatsku.

- **Izvor:** [Open Food Facts](https://world.openfoodfacts.org/data), službena datoteka s cijelom bazom, stanje 28. 12. 2026.
- **Što je promijenjeno:** zadržani su samo proizvodi označeni za Hrvatsku i 20 stupaca. Vrijednosti nisu mijenjane.
- **Veličina:** 8297 redaka, 8296 različitih barkodova. Barkod 3856003909850 pojavljuje se dvaput.
- **Podaci nisu očišćeni.** Mnogim proizvodima nedostaju sastojci ili nutritivne vrijednosti, a ima i pogrešaka jer bazu popunjavaju korisnici.

### Stupci

| Stupac | Značenje |
|---|---|
| `code` | barkod |
| `product_name`, `brands` | naziv i marka |
| `countries_tags` | zemlje u kojima se proizvod prodaje |
| `ingredients_text` | sastojci s deklaracije |
| `additives_n`, `additives_tags` | broj i popis aditiva |
| `nova_group` | NOVA skupina, od 1 do 4 |
| `pnns_groups_1` | kategorija proizvoda |
| `energy-kcal_100g` | energija u kcal na 100 g |
| `fat_100g`, `saturated-fat_100g` | masti i zasićene masti, g na 100 g |
| `carbohydrates_100g`, `sugars_100g` | ugljikohidrati i šećeri, g na 100 g |
| `fiber_100g`, `proteins_100g`, `salt_100g` | vlakna, bjelančevine i sol, g na 100 g |
| `nutriscore_grade` | Nutri-Score ocjena |
| `states_tags`, `last_modified_datetime` | stanje unosa i zadnja izmjena |

`additives_n`, `additives_tags` i `nutriscore_grade` ne koristimo kao prediktore. NOVA skupina računa se i iz aditiva, a Nutri-Score i iz šećera, pa bi modelu odali odgovor.

### Učitavanje u R-u

```r
library(readr)

proizvodi <- read_tsv(
  "podaci/open_food_facts_hrvatska_2026-12-28.tsv",
  quote = "",
  col_types = cols(code = col_character())
)
```

Barkod se čita kao tekst jer neki počinju nulom. Zato datoteku nemojte spremati iz Excela.

## Pokretanje

Skripte se pokreću redom, iz glavne mape projekta.

| Skripta | Što radi |
|---|---|
| `R/01_ciscenje.R` | čisti podatke i dijeli ih na trening i test |
| `R/02_klasifikacija_treniranje.R` | bira hiperparametre 10-strukom cross-validacijom, samo na trening skupu |
| `R/03_klasifikacija_rezultati.R` | trenira konačne modele, jednom ih provjerava na testu i sprema tablice i grafove |
| `R/opis_podataka.R` | crta grafove za opis podataka; treba samo skriptu `01` |
| `R/rucni_primjer.R` | provjerava ručni izračun grananja iz teorije; treba samo skriptu `01` |
| `R/dalex_klasifikacija.R` | objašnjava klasifikacijske modele (DALEX, DALEXtra); treba skriptu `03`, traje oko 5 minuta |
| `R/vaznost_klasifikacija.R` | određuje važnost prediktora i pokreće Borutu; treba skripte `03` i `dalex_klasifikacija`, traje oko minutu i pol |

Skripta `02` koristi 8 jezgri procesora. Može se pokrenuti i samo za neke modele:

```
Rscript R/02_klasifikacija_treniranje.R suma_tablica boosting_prosireno
```

Potrebni paketi:

```r
install.packages(c("tidyverse", "tidymodels", "baguette", "ranger", "xgboost", "rpart.plot", "mirai", "DALEX", "DALEXtra", "Boruta"))
```

## Licence

- **Kod:** MIT, vidi [LICENSE](LICENSE).
- **Podaci u mapi `podaci/`:** © suradnici projekta Open Food Facts. Baza je dostupna pod licencom [Open Database License (ODbL) 1.0](https://opendatacommons.org/licenses/odbl/1-0/), a njezin sadržaj pod licencom [Database Contents License (DbCL) 1.0](https://opendatacommons.org/licenses/dbcl/1-0/). MIT licenca za njih ne vrijedi. Izvedene baze koje se javno objave moraju ostati pod ODbL-om.
