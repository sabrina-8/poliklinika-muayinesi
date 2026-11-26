# Poliklinikanın müayinəsi: Shiny dashboard

DA202 yekun layihəsinin interaktiv hissəsi. Müəllif: Sabrina Sadıxova.

## Necə işə salmaq

1. RStudio-da `app.R` faylını açın.
2. Yuxarıdakı **Run App** düyməsini sıxın (və ya konsolda `shiny::runApp()`).

Lazım olan paketlər: `shiny`, `bslib`, `data.table`, `dplyr`, `ggplot2`, `plotly`, `DT`.

## Fayllar

| Fayl | Nə edir |
|---|---|
| `app.R` | Tətbiqin özü: `ui` (görünüş) və `server` (hesablamalar) |
| `hazirliq.R` | Hesabatın (Rmd) kodunu işə salır və tətbiq üçün kiçik cədvəlləri `data/shiny_data.rds`-ə yazır |
| `data/shiny_data.rds` | Hazır məlumat (0,5 MB): vizitlər, əhali, səbəblər, anomaliyalar, fərziyyələr, proqnoz sıraları |
| `www/code_academy_logo.png` | Loqo |

`data/shiny_data.rds` artıq hazırdır. Onu yenidən yaratmaq üçün `Shiny` qovluğunda `source("hazirliq.R")` (təxminən 4 dəqiqə).

## Tablar

| Tab | Nə göstərir |
|---|---|
| Ümumi baxış | 4 əsas rəqəm, illik vizitlər, vizit növləri, əsas nəticələr |
| Vizitlər | İl, yaş, cins və vizit növü filtrləri; vizit sayı və ya 100 nəfərə vizit; CSV yükləmə |
| Pasiyentlər | Yaş piramidası, vəfat sayı illər və yaş üzrə, orta vəfat yaşı |
| Səbəblər | Səbəb qrupları və ən çox yazılan səbəblər, filtrlərlə |
| Anomaliyalar | 29 keyfiyyət problemi (axtarışla), CDC normaları ilə müqayisə, süni məlumatın izləri |
| Fərziyyələr | F1–F7: H0/H1, qrafik, p-dəyər, R-in tam çıxışı |
| Proqnoz | 3 sıra, 2 model, 2 yoxlama üsulu; model tətbiqin içində `lm()` ilə qurulur |
| Haqqında | Məlumat, metodlar, məhdudiyyətlər |
