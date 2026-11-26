# Shiny tətbiqi üçün məlumatın hazırlanması
#
# Bu skript hesabatın (Rmd) bütün kodunu işə salır: təmizləmə, təhlil, fərziyyələr və proqnoz.
# Sonra tətbiq üçün lazım olan kiçik (qruplaşdırılmış) cədvəlləri data/shiny_data.rds faylına yazır.
# Niyə: observations cədvəlində 5,4 milyon sətir var, tətbiq hər açılanda onu təmizləsəydi, çox yavaş olardı.
# Qruplaşdırılmış cədvəllərdə rəqəmlər hesabatdakı ilə eynidir, sadəcə sətir azdır.
#
# İşə salmaq: Shiny qovluğunda olarkən source("hazirliq.R") (təxminən 4 dəqiqə)

library(data.table)
library(dplyr)
library(lubridate)

# 1. Hesabatın kodunu Rmd-dən çıxarıb işə salırıq (purl() Rmd-dəki bütün R kodunu ayrıca .R faylına yazır)
shiny_qovluq = getwd()
setwd("..")
kod = knitr::purl("DA Yekun Layihə Sabrina S 20261112.Rmd", output = tempfile(fileext = ".R"), quiet = TRUE)
pdf(NULL)
source(kod, encoding = "UTF-8")
dev.off()
setwd(shiny_qovluq)

# Yaş qruplarının adını qısaldırıq: "1. 0-17 (uşaq)" → "0-17"; factor() sıranı saxlayır
yas_sira = c("0-17", "18-24", "25-44", "45-64", "65+")
yas_qisa = function(x) factor(sub(" \\(.*\\)$", "", sub("^\\d\\. ", "", x)), levels = yas_sira)

# 2. Vizitlər: hər il, ay, həftə günü, vizit qrupu, yaş qrupu, cins və səbəb qrupu üzrə say
# enc_v-də hər sətir bir real vizitdir (1 249 498), ona görə .N vizit sayıdır
vizit = enc_v[, .(vizit_sayi = .N), by = .(il, ay, gun = wday(tarix, week_start = 1), vizit_qrupu, vizit_yas_kat, cins, sebeb_qrupu)]
vizit[, yas := yas_qisa(vizit_yas_kat)]
vizit[, vizit_qrupu := sub("^\\d\\. ", "", vizit_qrupu)]
vizit$vizit_yas_kat = NULL

# 3. Əhali: hər ilin ortasında (1 iyul) sağ olan pasiyentlər, yaş qrupu və cins üzrə; "100 nəfərə vizit" üçün lazımdır
ehali_il = rbindlist(lapply(2010:2017, function(i) {
  orta = as.Date(paste0(i, "-07-01"))
  pts |> filter(BIRTHDATE <= orta, is.na(DEATHDATE) | DEATHDATE > orta) |>
    mutate(yas16 = floor(as.numeric(orta - BIRTHDATE) / 365.25),
           yas = factor(case_when(yas16 < 18 ~ "0-17", yas16 < 25 ~ "18-24", yas16 < 45 ~ "25-44", yas16 < 65 ~ "45-64", TRUE ~ "65+"), levels = yas_sira)) |>
    group_by(il = i, yas, cins) |> summarise(ehali_sayi = n(), .groups = "drop")
}))

# 4. Səbəblər: səbəbi yazılmış vizitlər, il, yaş qrupu və cins üzrə
sebeb = enc_v[!is.na(sebeb_en), .(vizit_sayi = .N), by = .(il, vizit_yas_kat, cins, sebeb_qrupu, sebeb_en)]
sebeb[, yas := yas_qisa(vizit_yas_kat)]
sebeb$vizit_yas_kat = NULL

# Ən çox yazılan 30 səbəbin tərcüməsi (ilk 10-u hesabatdakı sebeb_luget-dən)
sebeb_tercume = rbind(sebeb_luget, data.table(
  sebeb_en = c("Acute bacterial sinusitis (disorder)", "Concussion with no loss of consciousness", "Malignant tumor of colon",
               "Escherichia coli urinary tract infection", "Fracture of forearm", "Injury of tendon of the rotator cuff of shoulder",
               "Fracture of clavicle", "Fracture of ankle", "Fracture subluxation of wrist", "Drug overdose", "Alzheimer's disease (disorder)",
               "Overlapping malignant neoplasm of colon", "First degree burn", "Cystitis", "Suspected lung cancer (situation)", "Appendicitis",
               "Fetus with chromosomal abnormality", "Concussion with loss of consciousness",
               "Primary small cell malignant neoplasm of lung  TNM stage 4 (disorder)", "Second degree burn"),
  sebeb_adi = c("Kəskin bakterial sinusit", "Beyin silkələnməsi (huş itkisi olmadan)", "Yoğun bağırsağın bədxassəli şişi",
                "E. coli sidik yolu infeksiyası", "Önqol sınığı", "Çiyin vətərinin zədəsi",
                "Körpücük sümüyünün sınığı", "Topuq sınığı", "Bilək sınığı", "Narkotikin həddindən artıq dozası", "Alzheimer xəstəliyi",
                "Yoğun bağırsağın yayılmış şişi", "Birinci dərəcəli yanıq", "Sistit", "Ağciyər xərçəngi şübhəsi", "Appendisit",
                "Dölün xromosom anomaliyası", "Beyin silkələnməsi (huş itkisi ilə)",
                "Ağciyər xərçəngi, 4-cü mərhələ", "İkinci dərəcəli yanıq")
))
sebeb = left_join(sebeb, sebeb_tercume, by = "sebeb_en") |> as.data.table()
sebeb[is.na(sebeb_adi), sebeb_adi := sebeb_en]

# 5. Pasiyentlər: sağ olanlar (yaş piramidası) və vəfat edənlər (il, cins, vəfat yaşı)
sag = t31 |> ungroup() |> mutate(yas = yas_qisa(yas_kat)) |> select(yas, cins, pasiyent_sayi) |> as.data.table()
olum = pts |> filter(!is.na(DEATHDATE)) |> group_by(il = year(DEATHDATE), cins, yas_qrup = yas_qisa(yas_kat)) |>
  summarise(olum_sayi = n(), yas_cemi = sum(yas), .groups = "drop") |> as.data.table()

# 6. Anomaliyalar və real normalarla müqayisə (hesabatın 2.1, 2.3 və 2.4 bölmələri)
norma = rbind(
  t55_1 |> mutate(gosterici = "Piylənmə (BKİ ≥ 30), %") |> select(gosterici, qrup = yas_q, menbe, deyer = faiz),
  t56_1 |> mutate(gosterici = "Hipertoniya (≥ 130/80), %") |> select(gosterici, qrup = yas_q, menbe, deyer = faiz),
  t57_1 |> mutate(gosterici = "Diabet (HbA1c ≥ 6,5), %") |> select(gosterici, qrup = yas_q, menbe, deyer = faiz),
  t54_1 |> mutate(qrup = sub("^\\d\\. ", "", gosterici), gosterici = "100 nəfərə illik vizit") |> select(gosterici, qrup, menbe, deyer)
) |> as.data.table()

# 7. Fərziyyələr: hər testin nəticəsi və qrup cədvəlləri
f5_cedvel = olu_pts |> group_by(cins) |> summarise(pasiyent_sayi = n(), orta_yas = round(mean(yas), 1))
ferziyye = list(
  cedvel = t69,
  f1 = t64, f2 = t65, f3 = t66, f4 = t67, f5 = f5_cedvel, f6 = t68, f7 = t68_1,
  test = list(f1 = test_f1, f2 = test_f2, f3 = test_f3, f4 = test_f4, f5 = test_f5),
  f6_xulase = summary(m6), f6_r = cor(lipid16$triqliserid, lipid16$hdl),
  f6_noqte = lipid16 |> select(triqliserid, hdl),
  f7_xulase = summary(test_f7), f7_tukey = TukeyHSD(test_f7)
)

# 8. Proqnoz: aylıq sıralar (2011-ci ilin yanvarı - 2017-nin apreli); modeli tətbiq özü qurur
proqnoz = list(
  vizit = ayliq |> select(il, ay, ay_no, say = vizit_sayi),
  olcu  = lab_ayliq |> select(il, ay, ay_no, say = olcu_sayi),
  yasli = yasli_ayliq |> select(il, ay, ay_no, say = vizit_sayi)
)

# 9. Hamısını bir fayla yazırıq
shiny_data = list(
  esas = t30, vizit = vizit, ehali = ehali_il, sebeb = sebeb, sag = sag, olum = olum,
  anomaliya = t51, norma = norma, bagirsaq = t59,
  ferziyye = ferziyye, proqnoz = proqnoz
)
dir.create("data", showWarnings = FALSE)
saveRDS(shiny_data, "data/shiny_data.rds")
cat("Hazırdır:", round(file.size("data/shiny_data.rds") / 1e6, 1), "MB\n")
