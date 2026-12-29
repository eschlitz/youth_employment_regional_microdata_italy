# Adapting the code to another region

The code is set up for **Basilicata**. To analyse another Italian region,
change two lines at the top of `R/functions.R`:

```r
region_code <- 17L
region_name <- "Basilicata"
```

For example, for Puglia:

```r
region_code <- 16L
region_name <- "Puglia"
```

Then run scripts `02`, `03` and `04` again. Italy remains the comparison term,
and group and file names update automatically.

## ISTAT region codes

| Code | Region | Code | Region |
|---|---|---|---|
| 1 | Piemonte | 11 | Marche |
| 2 | Valle d'Aosta | 12 | Lazio |
| 3 | Lombardia | 13 | Abruzzo |
| 4 | Trentino-Alto Adige | 14 | Molise |
| 5 | Veneto | 15 | Campania |
| 6 | Friuli-Venezia Giulia | 16 | Puglia |
| 7 | Liguria | 17 | Basilicata |
| 8 | Emilia-Romagna | 18 | Calabria |
| 9 | Toscana | 19 | Sicilia |
| 10 | Umbria | 20 | Sardegna |

## Please note

- The region code is stored in `REG` up to 2020 and in `REGMCR` from 2021.
  Check the codes in the ISTAT record layout before changing region: some
  small regions may be merged in the public use files.
- In small regions, some estimates rely on few cases.
- Script `02` stops if the weights of a quarter deviate by more than 20% from
  the median of the year. In a small region this may be due to sampling rather
  than to an error in the data.
