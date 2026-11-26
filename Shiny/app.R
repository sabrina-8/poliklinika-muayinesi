# Poliklinikanın müayinəsi: interaktiv dashboard (R Shiny)
# Müəllif: Sabrina Sadıxova, DA202
#
# Tətbiq iki hissədən ibarətdir:
#   ui     - səhifənin görünüşü: tablar, filtrlər, qrafiklərin yeri
#   server - hesablamalar: istifadəçinin seçiminə (input) görə cədvəl və qrafikləri (output) yenidən qurur
# Məlumat hazirliq.R ilə hesabatın kodundan hazırlanıb (data/shiny_data.rds).
# İşə salmaq: RStudio-da bu faylı açıb "Run App" düyməsini sıxmaq.

library(shiny)
library(bslib)
library(data.table)
library(dplyr)
library(ggplot2)
library(plotly)
library(DT)

d = readRDS("data/shiny_data.rds")

# ---------------------------------------------------------------------------
# Ümumi parametrlər
# ---------------------------------------------------------------------------

goy     = "#17324D"
firuze  = "#168C8C"
mercan  = "#D98272"
qirmizi = "#B3503C"
boz     = "#9FB4C8"

yas_sira   = c("0-17", "18-24", "25-44", "45-64", "65+")
vizit_sira = sort(unique(d$vizit$vizit_qrupu))
gun_adlari = c("B.e.", "Ç.a.", "Çər.", "C.a.", "Cümə", "Şənbə", "Bazar")
ay_adlari  = c("Yan", "Fev", "Mar", "Apr", "May", "İyn", "İyl", "Avq", "Sen", "Okt", "Noy", "Dek")

# Rəqəmlərin yazılışı: 1249498 → "1 249 498", 15.34 → "15,3%"
eded  = function(x) format(round(x), big.mark = " ", scientific = FALSE, trim = TRUE)
onluq = function(x, r = 1) format(round(x, r), nsmall = r, decimal.mark = ",", big.mark = " ", trim = TRUE)
faiz  = function(x, r = 1) paste0(onluq(x, r), "%")

# p-dəyər: "p < 0,0001" və ya "p = 0,1912"
p_yaz = function(p) if (p < 0.0001) "p < 0,0001" else paste0("p = ", onluq(p, 4))

# Bütün qrafiklər üçün eyni görünüş
tema_qrafik = theme_minimal(base_size = 14) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        legend.position = "top", plot.title = element_blank())
tema_yatiq = tema_qrafik + theme(panel.grid.major.x = element_line(color = "#E3E8EE"), panel.grid.major.y = element_blank())

# Oxdakı rəqəmlər "150 000" kimi; yuxarıda etiketlər üçün boş yer qalsın
y_eded = scale_y_continuous(labels = eded, expand = expansion(mult = c(0, 0.18)))
y_yer  = scale_y_continuous(expand = expansion(mult = c(0, 0.18)))
y_yatiq = scale_y_continuous(expand = expansion(mult = c(0, 0.3)))   # üfüqi sütunlarda yazı sağda olduğu üçün daha çox yer

# Etiketin sütundan məsafəsi: ən böyük dəyərin müəyyən hissəsi qədər (bütün sütunlarda eyni boşluq)
ust = function(y, pay = 0.07) y + max(y, na.rm = TRUE) * pay

# ggplot-u interaktiv plotly-yə çevirir; text estetikası kursor gələndə görünən yazıdır
plotla = function(p) {
  ggplotly(p, tooltip = "text") |>
    config(displayModeBar = FALSE) |>
    layout(font = list(family = "IBM Plex Sans, Arial", size = 13),
           legend = list(orientation = "h", x = 0, y = 1.15),
           margin = list(t = 40))
}

# Səhifənin rəng və şrift mövzusu (təqdimatdakı rənglər)
tema = bs_theme(
  version = 5, bg = "#F6F8FA", fg = "#344454", primary = goy, secondary = firuze,
  success = "#2F6B52", danger = qirmizi, "font-size-base" = "1.02rem",
  base_font = font_collection("IBM Plex Sans", "Arial", "sans-serif"),
  heading_font = font_collection("IBM Plex Serif", "Georgia", "serif")
)

# Bölmənin başlığı: nömrə, başlıq və bölmənin cavab verdiyi sual
bolme = function(nomre, basliq, sual) {
  div(class = "bolme",
      span(class = "bolme-nomre", nomre),
      div(h3(class = "bolme-basliq", basliq), p(class = "bolme-sual", sual)))
}

# Qrafik kartı: başlıq, qrafik və altında "Nə görürük" izahı
qrafik_kart = function(basliq, cixis, gorduk = NULL) {
  card(class = "qrafik-kart", full_screen = TRUE,
       card_header(basliq),
       card_body(cixis),
       if (!is.null(gorduk)) card_footer(tags$b("Nə görürük: "), gorduk))
}

# Filtr zolağı: bütün filtrlər bir sətirdə, qrafiklərin üstündə
filtr_zolagi = function(...) {
  card(class = "filtr-kart",
       card_body(div(class = "filtr-basliq", icon("filter"), " Filtrlər: seçimi dəyişin, aşağıdakı rəqəm və qrafiklər yenilənəcək"),
                 layout_columns(fill = FALSE, ...)))
}

# Səhifənin məzmunu ortada, oxumaq üçün rahat enlikdə
sehife = function(...) div(class = "sehife", ...)

# ---------------------------------------------------------------------------
# Fərziyyələrin mətnləri (hesabatın 3.1 bölməsi)
# ---------------------------------------------------------------------------

ferziyyeler = list(
  f1 = list(ad = "F1 · Kişilər profilaktikaya az gəlirmi? (45+ yaş)", usul = "t-test (iki qrupun ortası; 0/1 sütununun ortası paydır)",
            h0 = "45 yaşdan böyük kişi və qadınlarda profilaktik müayinədən keçənlərin payı eynidir.",
            h1 = "Bu pay fərqlidir.",
            serh = "Fərq tapılmadı: kişilərin 15,3%-i, qadınların 15,0%-i il ərzində profilaktik müayinədən keçib. Real həyatda kişilər az gəlir, bu məlumatda isə belə fərq yoxdur. Amma hər 7 nəfərdən yalnız 1-i müayinədən keçir, yəni dəvət hər iki cins üçün lazımdır."),
  f2 = list(ad = "F2 · Astmalı uşaqlar təcili yardıma çox gəlirmi?", usul = "t-test (iki qrupun ortası)",
            h0 = "Astması olan və olmayan uşaqların təcili vizit sayı eynidir.",
            h1 = "Bu say fərqlidir.",
            serh = "Astmalı uşaqların 18,4%-i il ərzində ən azı bir dəfə təcili yardıma gəlib, digər uşaqların isə 9,0%-i: iki dəfə çox. 1 253 uşaq üçün nəzarət proqramı təcili yükü azalda bilər."),
  f3 = list(ad = "F3 · Asılılıq müalicəsi alanlar təcili yardıma çox gəlirmi?", usul = "t-test (iki qrupun ortası)",
            h0 = "Narkotik asılılığı üzrə müalicə alan və almayan böyüklərin təcili vizit sayı eynidir.",
            h1 = "Bu say fərqlidir.",
            serh = "Müalicə alanların 34,0%-i təcili yardıma gəlib, digər böyüklərin 6,8%-i: 5 dəfə çox. Onların təcili vizitlərinin 80%-i həddindən artıq dozadır. Bu 889 nəfər üçün müalicədən sonra da nəzarət lazımdır."),
  f4 = list(ad = "F4 · Həyatın son ilində vizitlər artırmı? (65+ yaş)", usul = "t-test (iki qrupun ortası)",
            h0 = "65+ yaşlıların həyatının son ilindəki vizit sayı sağ qalan həmyaşıdlarının illik vizit sayı ilə eynidir.",
            h1 = "Bu say fərqlidir.",
            serh = "Həyatın son ilində ildə 1,98 vizit, sağ qalanlarda 1,68: təxminən 18% çox. İllik vizit sayı birdən artan yaşlı pasiyentə daha çox diqqət lazımdır."),
  f5 = list(ad = "F5 · Kişi və qadının vəfat yaşı fərqlidirmi?", usul = "t-test və 95% etibarlılıq intervalı",
            h0 = "Kişi və qadınların orta vəfat yaşı eynidir.",
            h1 = "Orta vəfat yaşı fərqlidir.",
            serh = "Qadınlar orta hesabla 58,1, kişilər 56,1 yaşında vəfat edib. 95% intervala görə qadınlar 1,5–2,4 il gec vəfat edir."),
  f6 = list(ad = "F6 · Triqliserid ilə HDL əlaqəlidirmi?", usul = "Korrelyasiya və xətti reqressiya (lm)",
            h0 = "Triqliserid ilə HDL arasında əlaqə yoxdur.",
            h1 = "Triqliserid ilə HDL arasında əlaqə var.",
            serh = "Güclü mənfi əlaqə: r = −0,81, R² = 0,66. Triqliserid hər 10 vahid artanda HDL orta hesabla 1,4 vahid azalır. Triqliseridi 200-dən yuxarı olanların 96–97%-ində HDL 40-dan aşağıdır. Nöqtələr bloklar şəklindədir: bu, sintetik məlumatın izidir."),
  f7 = list(ad = "F7 · Vizit sayı yaş qrupları arasında fərqlidirmi?", usul = "ANOVA (3+ qrupun ortası) və Tukey testi",
            h0 = "Bütün yaş qruplarında bir nəfərə düşən orta illik vizit sayı eynidir.",
            h1 = "Ən azı bir qrupun ortası fərqlidir.",
            serh = "Körpə (<1 yaş) ildə 5,82 dəfə, 1–17 yaşlı uşaq 2,51 dəfə, böyük isə 1,42–1,67 dəfə gəlir: körpə təxminən 4 dəfə çox. Tukey testinə görə bütün cütlər fərqlidir, amma böyüklər arasında fərq cəmi 0,1–0,25 vizitdir.")
)
ferziyye_secim = setNames(names(ferziyyeler), sapply(ferziyyeler, `[[`, "ad"))

# Ana səhifədəki bölmələr siyahısı: hansı tabda nə var (düymə həmin taba keçir)
bolmeler = list(
  list(id = "Ümumi baxış",  ikon = "chart-line",   metn = "Hər il neçə vizit olur və hansı növdə"),
  list(id = "Vizitlər",     ikon = "user-doctor",  metn = "Kim, nə vaxt gəlir: öz filtrlərinizlə"),
  list(id = "Pasiyentlər",  ikon = "hospital",     metn = "Yaş piramidası və vəfat hadisələri"),
  list(id = "Səbəblər",     ikon = "stethoscope",  metn = "İnsanlar niyə həkimə gəlir"),
  list(id = "Anomaliyalar", ikon = "magnifying-glass-chart", metn = "Məlumata nə qədər güvənmək olar"),
  list(id = "Fərziyyələr",  ikon = "heart-pulse",  metn = "7 fərziyyə: statistik testlər"),
  list(id = "Proqnoz",      ikon = "arrow-right",  metn = "2018 üçün 3 proqnoz")
)

# ---------------------------------------------------------------------------
# Görünüş (CSS) və animasiya (JavaScript)
# ---------------------------------------------------------------------------

stil = tags$style(HTML("
  .sehife { max-width: 1180px; margin: 0 auto; padding: 8px 4px 48px; }
  .bolme { display: flex; gap: 16px; align-items: flex-start; margin: 26px 0 14px; }
  .bolme-nomre { flex: 0 0 auto; width: 40px; height: 40px; border-radius: 50%; background: #17324D; color: #F6F8FA;
                 display: flex; align-items: center; justify-content: center; font-weight: 600; font-size: 1.1rem; }
  .bolme-basliq { margin: 0 0 2px; color: #17324D; font-size: 1.45rem; }
  .bolme-sual { margin: 0; color: #5B6B7A; }
  .card { margin-bottom: 22px; border-color: #DCE3EA; }
  .card-header { background: #FDFEFE; font-weight: 600; color: #17324D; }
  .card-footer { background: #F3F7F9; color: #344454; font-size: .95rem; }
  .filtr-kart { background: #EAF0F5; border: none; }
  .filtr-kart, .filtr-kart .card-body, .filtr-kart .bslib-grid { overflow: visible !important; }
  .filtr-kart { position: relative; z-index: 20; }
  .selectize-dropdown { z-index: 2000 !important; }
  .filtr-basliq { color: #17324D; font-weight: 600; margin-bottom: 10px; }
  .bslib-value-box .value-box-value { font-family: 'IBM Plex Serif', Georgia, serif; }

  /* Ana səhifə: salamlama bloku */
  .salam { background: linear-gradient(135deg, #17324D 0%, #21405F 100%); color: #F6F8FA; border-radius: 22px;
           padding: 44px 48px 36px; margin: 20px 0 26px; position: relative; overflow: hidden; }
  .salam h1 { font-size: 2.6rem; margin-bottom: 10px; color: #FFFFFF; }
  .salam p.alt { font-size: 1.15rem; color: #C3D3E2; max-width: 640px; }
  .ekg { width: 100%; height: 120px; margin: 18px 0 8px; }
  .ekg-xett { fill: none; stroke: #7FD3CE; stroke-width: 3.5; stroke-linecap: round; stroke-linejoin: round;
              stroke-dasharray: 1400; stroke-dashoffset: 1400; animation: ekg-ciz 3.2s linear infinite; }
  .ekg-fon { fill: none; stroke: rgba(127, 211, 206, .18); stroke-width: 3.5; }
  @keyframes ekg-ciz { 0% { stroke-dashoffset: 1400; } 70% { stroke-dashoffset: 0; } 100% { stroke-dashoffset: 0; opacity: 0; } }
  .urek { position: absolute; right: 48px; top: 40px; font-size: 3.4rem; color: #F2A897; animation: doyun 1.6s ease-in-out infinite; }
  @keyframes doyun { 0%, 100% { transform: scale(1); } 15% { transform: scale(1.18); } 30% { transform: scale(1); } 45% { transform: scale(1.12); } }
  @media (prefers-reduced-motion: reduce) { .ekg-xett { animation: none; stroke-dashoffset: 0; } .urek { animation: none; } }
  /* Salamlama blokunun fonunda üzən tibbi ikonlar */
  .uzen { position: absolute; color: rgba(127, 211, 206, .13); animation: uz 9s ease-in-out infinite; pointer-events: none; }
  .uzen.u1 { right: 22%; top: 18px; font-size: 2.6rem; }
  .uzen.u2 { right: 9%; bottom: 26px; font-size: 3.2rem; animation-delay: -3s; }
  .uzen.u3 { right: 34%; bottom: 40px; font-size: 2rem; animation-delay: -6s; }
  @keyframes uz { 0%, 100% { transform: translateY(0) rotate(0); } 50% { transform: translateY(-14px) rotate(8deg); } }
  .salam .etiketler { display: flex; flex-wrap: wrap; gap: 8px; margin: 4px 0 18px; }
  .salam .etiket { background: rgba(127, 211, 206, .15); color: #BFEAE7; border: 1px solid rgba(127, 211, 206, .35);
                   border-radius: 999px; padding: 4px 14px; font-size: .92rem; }

  /* Rəqəm qutuları: siçan üstündə yüngülcə qalxır */
  .bslib-value-box { transition: transform .2s ease, box-shadow .2s ease; }
  .bslib-value-box:hover { transform: translateY(-4px); box-shadow: 0 10px 24px rgba(23, 50, 77, .18); }

  /* Əsas nəticələr: rəngli kartlar, növbə ilə görünür */
  .netice-kart { border-radius: 18px; padding: 20px 22px; height: 100%; color: #FFFFFF; position: relative; overflow: hidden;
                 opacity: 0; transform: translateY(18px); animation: gorun .6s ease forwards; transition: transform .2s ease; }
  .netice-kart:hover { transform: translateY(-4px) !important; }
  .netice-kart .ikon { position: absolute; right: 16px; top: 14px; font-size: 2.2rem; opacity: .25; }
  .netice-kart .boyuk { font-family: 'IBM Plex Serif', Georgia, serif; font-size: 1.9rem; font-weight: 600; line-height: 1.1; position: relative; }
  .netice-kart .kicik { font-size: .98rem; margin-top: 6px; opacity: .92; }
  .nk1 { background: #17324D; } .nk2 { background: #168C8C; animation-delay: .12s; } .nk3 { background: #B3503C; animation-delay: .24s; }
  .nk4 { background: #D98272; animation-delay: .36s; } .nk5 { background: #5B6B7A; animation-delay: .48s; }
  @keyframes gorun { to { opacity: 1; transform: translateY(0); } }
  @media (prefers-reduced-motion: reduce) { .uzen, .netice-kart { animation: none; opacity: 1; transform: none; } }

  .basla { background: #D98272; border: none; color: #FFFFFF; font-weight: 600; padding: 10px 26px; border-radius: 999px; font-size: 1.05rem; }
  .basla:hover { background: #B3503C; color: #FFFFFF; }
  .addim { background: #FDFEFE; border: 1px solid #DCE3EA; border-radius: 16px; padding: 20px 22px; height: 100%; }
  .addim-nomre { color: #168C8C; font-weight: 700; font-size: 1.6rem; }
  a.bolme-link { display: flex !important; flex-direction: row; gap: 14px; align-items: center; padding: 14px 18px; border: 1px solid #DCE3EA; border-radius: 14px;
                background: #FDFEFE; color: #344454; text-decoration: none; height: 100%; }
  .bolme-link:hover { border-color: #168C8C; background: #F3FAFA; color: #17324D; }
  .bolme-link .fa { color: #168C8C; }
  .bolme-link b { color: #17324D; }

  /* Yuxarı qayıtmaq düyməsi */
  .yuxari { position: fixed; right: 22px; bottom: 22px; width: 46px; height: 46px; border-radius: 50%; background: #17324D;
            color: #FFFFFF; display: flex; align-items: center; justify-content: center; box-shadow: 0 4px 14px rgba(23, 50, 77, .25);
            z-index: 1000; text-decoration: none; }
  .yuxari:hover { background: #168C8C; color: #FFFFFF; }

  /* Əlaqə */
  .elaqe a { display: flex; gap: 12px; align-items: center; padding: 10px 0; color: #17324D; text-decoration: none; font-size: 1.05rem; }
  .elaqe a:hover { color: #168C8C; }
"))

# Ana səhifədəki 4 rəqəm 0-dan sayılaraq görünür (data-son = son dəyər)
say_animasiya = tags$script(HTML("
  document.addEventListener('DOMContentLoaded', function () {
    // Tab dəyişəndə səhifə yuxarıdan açılsın
    document.addEventListener('shown.bs.tab', function () { window.scrollTo({ top: 0 }); });
    document.querySelectorAll('.say-animasiya').forEach(function (el) {
      var son = parseInt(el.dataset.son), t0 = null, muddet = 1600;
      function addim(t) {
        if (!t0) t0 = t;
        var p = Math.min((t - t0) / muddet, 1), x = Math.round(son * (1 - Math.pow(1 - p, 3)));
        el.textContent = x.toLocaleString('ru-RU').replace(/\\u00a0/g, ' ');
        if (p < 1) requestAnimationFrame(addim);
      }
      requestAnimationFrame(addim);
      // Brauzer animasiyanı dayandırsa belə 2 saniyədən sonra son rəqəm görünsün
      setTimeout(function () { el.textContent = son.toLocaleString('ru-RU').replace(/\\u00a0/g, ' '); }, 2000);
    });
  });
"))

say_box = function(basliq, deyer, alt, tema_ad = "primary") {
  value_box(basliq, span(class = "say-animasiya", `data-son` = deyer, "0"), p(alt), theme = tema_ad)
}

ekg_svg = HTML('
  <svg class="ekg" viewBox="0 0 1000 120" preserveAspectRatio="none" aria-label="Kardioqram xətti">
    <path class="ekg-fon" d="M0 70 H180 L200 70 L215 30 L232 110 L250 15 L268 95 L282 70 H460 L480 70 L495 30 L512 110 L530 15 L548 95 L562 70 H740 L760 70 L775 30 L792 110 L810 15 L828 95 L842 70 H1000"/>
    <path class="ekg-xett" d="M0 70 H180 L200 70 L215 30 L232 110 L250 15 L268 95 L282 70 H460 L480 70 L495 30 L512 110 L530 15 L548 95 L562 70 H740 L760 70 L775 30 L792 110 L810 15 L828 95 L842 70 H1000"/>
  </svg>')

# ---------------------------------------------------------------------------
# UI: səhifənin görünüşü
# ---------------------------------------------------------------------------

ui = page_navbar(
  id = "menu",
  title = tags$span(tags$img(src = "code_academy_logo.png", height = "28px", style = "margin-right:12px;background:#F6F8FA;border-radius:4px;padding:2px 6px"),
                    "Poliklinikanın müayinəsi"),
  theme = tema,
  navbar_options = navbar_options(bg = goy),
  fillable = FALSE,
  window_title = "Poliklinikanın müayinəsi",
  header = tagList(
    tags$head(tags$link(rel = "stylesheet",
      href = "https://fonts.googleapis.com/css2?family=IBM+Plex+Sans:wght@400;600&family=IBM+Plex+Serif:wght@600&display=swap"), stil),
    say_animasiya,
    tags$a(class = "yuxari", href = "#", onclick = "window.scrollTo({top: 0, behavior: 'smooth'}); return false;",
           title = "Yuxarı", icon("arrow-up"))
  ),

  # 0. Ana səhifə -----------------------------------------------------------
  nav_panel("Ana səhifə", icon = icon("house"),
    sehife(
      div(class = "salam",
        span(class = "urek", icon("heart-pulse")),
        span(class = "uzen u1", icon("stethoscope")),
        span(class = "uzen u2", icon("syringe")),
        span(class = "uzen u3", icon("pills")),
        h1("Xoş gəlmisiniz!"),
        p(class = "alt", "Bu interaktiv dashboard bir poliklinikanın 7 illik məlumatını göstərir: kim gəlir, nə vaxt və niyə gəlir, məlumata nə qədər güvənmək olar və 2018-də nə gözlənilir."),
        div(class = "etiketler",
            span(class = "etiket", "7 fərziyyə"), span(class = "etiket", "29 anomaliya"),
            span(class = "etiket", "2018 proqnozu"), span(class = "etiket", "CDC ilə müqayisə")),
        ekg_svg,
        actionButton("basla", tagList("Başla ", icon("arrow-right")), class = "basla")
      ),

      layout_column_wrap(width = 1/4, fill = FALSE,
        say_box("Sağ pasiyent", d$esas$say[2], "24.05.2017 tarixinə"),
        say_box("Real vizit", d$esas$say[4], "2010–2017"),
        say_box("Ölçmə və analiz", d$esas$say[5], "təmizlənmiş"),
        say_box("Vəfat edən pasiyent", d$esas$say[3], "bütün illər", "secondary")
      ),

      bolme("?", "Necə istifadə etməli", "Üç sadə addım"),
      layout_columns(col_widths = c(4, 4, 4), fill = FALSE,
        div(class = "addim", div(class = "addim-nomre", "1"), tags$b("Bölməni seçin"), p(class = "mb-0", "Yuxarıdakı menyudan və ya aşağıdakı siyahıdan. Bölmələr sıra ilə düzülüb.")),
        div(class = "addim", div(class = "addim-nomre", "2"), tags$b("Filtri dəyişin"), p(class = "mb-0", "İl, yaş, cins: rəqəmlər və qrafiklər dərhal yenilənir.")),
        div(class = "addim", div(class = "addim-nomre", "3"), tags$b("Siçanı qrafikin üstünə gətirin"), p(class = "mb-0", "Dəqiq rəqəm görünəcək. Hər qrafikin altında qısa nəticə var."))
      ),

      bolme("→", "Bölmələr", "Hansı sırada baxmaq tövsiyə olunur"),
      layout_column_wrap(width = 1/2, fill = FALSE, gap = "12px",
        !!!lapply(seq_along(bolmeler), function(i) {
          b = bolmeler[[i]]
          actionLink(paste0("get_", i), class = "bolme-link",
                     tagList(icon(b$ikon, class = "fa-lg"), div(tags$b(paste0(i, ". ", b$id)), br(), span(b$metn))))
        })
      ),

      bolme("!", "Əsas nəticələr", "Poliklinika nəyə hazır olmalıdır?"),
      layout_column_wrap(width = 1/5, fill = FALSE, gap = "14px",
        div(class = "netice-kart nk1", span(class = "ikon", icon("chart-line")), div(class = "boyuk", "179 min"),
            div(class = "kicik", tags$b("Ümumi vizit sabitdir."), " İldə təxminən 179 min, 2018-də də eyni.")),
        div(class = "netice-kart nk2", span(class = "ikon", icon("person-cane")), div(class = "boyuk", "+19,9%"),
            div(class = "kicik", tags$b("Yaşlı pasiyent artır."), " 65+ vizitləri 5 ildə artıb, 2018-də 25 166.")),
        div(class = "netice-kart nk3", span(class = "ikon", icon("truck-medical")), div(class = "boyuk", "×2 · ×5"),
            div(class = "kicik", tags$b("Təcili yardım."), " Astmalı uşaqlar 2 dəfə, asılılıq müalicəsi alanlar 5 dəfə çox.")),
        div(class = "netice-kart nk4", span(class = "ikon", icon("baby")), div(class = "boyuk", "5,8"),
            div(class = "kicik", tags$b("Körpələr tez-tez gəlir."), " Körpə ildə 5,8 dəfə, böyük 1,4–1,7 dəfə.")),
        div(class = "netice-kart nk5", span(class = "ikon", icon("clipboard-list")), div(class = "boyuk", "72%"),
            div(class = "kicik", tags$b("Qeydlər yaxşılaşmalıdır."), " Vizitlərin 72%-ində səbəb yazılmayıb, 29 problem var."))
      )
    )
  ),

  # 1. Ümumi baxış ----------------------------------------------------------
  nav_panel("Ümumi baxış",
    sehife(
      bolme("1", "Poliklinikanın yükü", "Hər il neçə vizit olur və bu vizitlər hansı növdədir?"),
      qrafik_kart("Hər il neçə vizit olub", plotlyOutput("umumi_il", height = "380px"),
                  "2011–2016-da hər il təxminən 178–180 min vizit var, yəni yük artmır. 2010 və 2017 natamam illərdir (24 may 2010 – 24 may 2017), ona görə boz rəngdədir."),
      qrafik_kart("Vizitlər hansı növdədir", plotlyOutput("umumi_nov", height = "360px"),
                  "Vizitlərin üçdə ikisindən çoxu (68,6%) adi ambulator qəbuldur, təcili vizitlər isə cəmi 4,4%-dir.")
    )
  ),

  # 2. Vizitlər -------------------------------------------------------------
  nav_panel("Vizitlər",
    sehife(
      bolme("2", "Kim, nə vaxt gəlir", "Öz seçiminizlə baxın: hansı il, hansı yaş, hansı cins, hansı vizit növü"),
      filtr_zolagi(col_widths = c(3, 3, 2, 4),
        sliderInput("v_il", "İllər", min = 2010, max = 2017, value = c(2011, 2016), step = 1, sep = ""),
        checkboxGroupInput("v_yas", "Vizit anındakı yaş", choices = yas_sira, selected = yas_sira, inline = TRUE),
        checkboxGroupInput("v_cins", "Cins", choices = c("Kişi", "Qadın"), selected = c("Kişi", "Qadın"), inline = TRUE),
        div(
          selectizeInput("v_nov", "Vizit növü", choices = vizit_sira, selected = vizit_sira, multiple = TRUE,
                         options = list(plugins = list("remove_button"))),
          radioButtons("v_olcu", "Göstərici", choices = c("Vizit sayı" = "say", "100 nəfərə vizit" = "100"), inline = TRUE)
        )
      ),
      layout_column_wrap(width = 1/3, fill = FALSE,
        value_box("Seçilmiş vizit", textOutput("v_kpi_say"), theme = "primary"),
        value_box("Bütün vizitlərin payı", textOutput("v_kpi_pay"), theme = "primary"),
        value_box("İldə 100 nəfərə vizit", textOutput("v_kpi_100"), theme = "secondary")
      ),
      qrafik_kart("İllər üzrə", plotlyOutput("v_il_qrafik", height = "340px"),
                  "Seçilmiş qrupda da illər arasında böyük fərq yoxdur. \"100 nəfərə vizit\" seçəndə qrupun böyüklüyü nəzərə alınır: vizit sayı ilin ortasında sağ olan pasiyent sayına bölünür."),
      qrafik_kart("Aylar üzrə (seçilmiş illərin cəmi)", plotlyOutput("v_ay_qrafik", height = "340px"),
                  "Real poliklinikada qışda vizitlər artır. Burada mövsümilik yoxdur: fevral yalnız günü az olduğu üçün aşağıdır."),
      qrafik_kart("Yaş qrupu üzrə", plotlyOutput("v_yas_qrafik", height = "340px"),
                  "Ən çox vizit uşaqlardadır. \"100 nəfərə vizit\" göstərir ki, uşaqlar həqiqətən daha tez-tez gəlir, sadəcə sayca çox deyillər."),
      qrafik_kart("Həftənin günləri", plotlyOutput("v_gun_qrafik", height = "320px"),
                  "Hər gün vizitlərin 14,3%-i, yəni düz 1/7. Şənbə və bazar iş günləri qədərdir: bu, süni məlumat izidir."),
      qrafik_kart("Vizit növü üzrə", plotlyOutput("v_nov_qrafik", height = "340px"),
                  "Seçilmiş vizitlərin hansı növdən ibarət olduğu."),
      div(class = "text-end",
          downloadButton("v_yukle", "Seçilmiş məlumatı yüklə (CSV)", class = "btn-outline-primary"))
    )
  ),

  # 3. Pasiyentlər ----------------------------------------------------------
  nav_panel("Pasiyentlər",
    sehife(
      bolme("3", "Pasiyentlərimiz kimlərdir", "Yaş və cins bölgüsü, vəfat hadisələri"),
      qrafik_kart("Sağ pasiyentlər: yaş piramidası (24.05.2017)", plotlyOutput("p_piramida", height = "380px"),
                  "Ən böyük qrup 45–64 yaşdır. Hər yaş qrupunda qadınlar bir az çoxdur, çünki kişilər daha çox vəfat edib (17 873 və 15 201)."),
      card(class = "qrafik-kart", full_screen = TRUE,
        card_header("Vəfat sayı illər üzrə"),
        card_body(
          radioButtons("p_cins", NULL, choices = c("Hamısı", "Kişi", "Qadın"), inline = TRUE),
          plotlyOutput("p_olum_il", height = "340px")
        ),
        card_footer(tags$b("Nə görürük: "), "Vəfat sayı 2011-dən 2016-ya 14,9% artıb, sağ pasiyent sayı isə sabitdir. Bu, vəfat sayıdır, ölüm riski deyil. 2017 natamam ildir.")
      ),
      qrafik_kart("Vəfat edənlər yaş qrupu üzrə (bütün illər)", plotlyOutput("p_olum_yas", height = "340px"),
                  "Ən çox vəfat 45–64 və 65+ yaşdadır. Hər yaş qrupunda kişilər qadınlardan çox vəfat edib."),
      qrafik_kart("Orta vəfat yaşı", plotlyOutput("p_olum_orta", height = "320px"),
                  "Qadınlar orta hesabla 2 il gec vəfat edir. Bu fərq F5 fərziyyəsində t-test ilə yoxlanılıb.")
    )
  ),

  # 4. Səbəblər -------------------------------------------------------------
  nav_panel("Səbəblər",
    sehife(
      bolme("4", "İnsanlar niyə həkimə gəlir", "Səbəb yalnız vizitlərin 28%-ində yazılıb, ona görə faizlər səbəbi yazılmış vizitlərə görədir"),
      filtr_zolagi(col_widths = c(3, 4, 2, 3),
        sliderInput("s_il", "İllər", min = 2010, max = 2017, value = c(2010, 2017), step = 1, sep = ""),
        checkboxGroupInput("s_yas", "Vizit anındakı yaş", choices = yas_sira, selected = yas_sira, inline = TRUE),
        checkboxGroupInput("s_cins", "Cins", choices = c("Kişi", "Qadın"), selected = c("Kişi", "Qadın"), inline = TRUE),
        sliderInput("s_top", "Neçə səbəb göstərilsin", min = 5, max = 15, value = 10)
      ),
      layout_column_wrap(width = 1/2, fill = FALSE,
        value_box("Səbəbi yazılmış vizit", textOutput("s_kpi_say"), theme = "primary"),
        value_box("Ən çox yazılan səbəb", textOutput("s_kpi_birinci"), theme = "secondary")
      ),
      qrafik_kart("Səbəb qrupları", plotlyOutput("s_qrup", height = "400px"),
                  "Ən böyük qruplar tənəffüs yolu infeksiyaları və hamiləlikdir. Yaş filtrini dəyişin: 18–44 yaşlı qadınlarda hamiləlik, uşaqlarda infeksiyalar öndədir."),
      qrafik_kart("Ən çox yazılan səbəblər", plotlyOutput("s_top_qrafik", height = "440px"),
                  "Normal hamiləlik, virus mənşəli sinusit, faringit və bronxit birlikdə yazılmış səbəblərin təxminən üçdə ikisidir.")
    )
  ),

  # 5. Anomaliyalar ---------------------------------------------------------
  nav_panel("Anomaliyalar",
    sehife(
      bolme("5.1", "29 keyfiyyət problemi", "Hər problem üçün nə etdik: sildik, düzəltdik və ya işarələdik"),
      card(card_body(fillable = FALSE,
        layout_columns(col_widths = c(4, 8), fill = FALSE,
          selectInput("a_cedvel", "Cədvəl", choices = c("Hamısı", "patients", "encounters", "observations")),
          p(class = "text-muted mt-4", "Sətir olaraq yalnız tam təkrarlar silindi. Qalan problemlər işarələndi və ya NA ilə əvəz olundu, çünki silmək faydalı məlumatı da itirərdi.")
        ),
        DTOutput("a_cedvel_tab", fill = FALSE)
      )),

      bolme("5.2", "Real normalarla müqayisə", "Rəqəmlərimiz ABŞ-ın rəsmi statistikasına (CDC) nə qədər yaxındır?"),
      card(class = "qrafik-kart", full_screen = TRUE,
        card_header("Bizim məlumat və real norma"),
        card_body(
          radioButtons("a_norma", NULL, choices = unique(d$norma$gosterici), inline = TRUE),
          plotlyOutput("a_norma_qrafik", height = "400px")
        ),
        card_footer(tags$b("Nə görürük: "), "Demoqrafiya və vizit növləri inandırıcıdır, klinik səviyyələr isə real deyil: məsələn, 40–59 yaşda piylənmə 96,6%, normada 44,8%. Normalar fərqli illərə aiddir, müqayisə təxminidir.")
      ),

      bolme("5.3", "Süni məlumatın izləri", "Real həyatda belə qaydalar olmur"),
      layout_column_wrap(width = 1/4, fill = FALSE,
        value_box("Kreatinin analizlərinin hamısı", "1,0", p("158 min analizin 100%-i eyni"), theme = "danger"),
        value_box("Təzyiq heç vaxt aşağı deyil", "100/70", p("hipotoniya mümkün deyil"), theme = "danger"),
        value_box("Yaddaş testində normal nəticə", "0", p("3 467 testdən"), theme = "danger"),
        value_box("SSN-lərin hamısı başlayır", "999", p("ABŞ-da belə nömrə verilmir"), theme = "danger"),
        value_box("Ağciyər xərçəngi yalnız", "45–65 yaş", theme = "secondary"),
        value_box("Ailə vəziyyəti yalnız", "27 yaşdan", theme = "secondary"),
        value_box("Həftəsonu vizitlərin payı", "28,6%", p("düz 2/7: bütün günlər bərabər"), theme = "secondary"),
        value_box("Eyni SSN fərqli insanlarda", "9 653", p("19 833 pasiyentdə təkrarlanır"), theme = "secondary")
      ),
      qrafik_kart("Yoğun bağırsaq xərçəngi ilə vizitlər", plotlyOutput("a_bagirsaq", height = "360px"),
                  "Yüzlərlə vizit yalnız 51, 56, 61, 66 və 71 yaşda, qonşu yaşlarda isə cəmi 2–95. Real həyatda xərçəng təqvimlə yaranmır.")
    )
  ),

  # 6. Fərziyyələr ----------------------------------------------------------
  nav_panel("Fərziyyələr",
    sehife(
      bolme("6", "Yeddi fərziyyə", "Qərar qaydası: alpha = 0,05. p < 0,05 olarsa H0-dan imtina edirik. Hər fərziyyədə 2016-cı il götürülüb"),
      filtr_zolagi(col_widths = 12,
        selectInput("f_sec", "Fərziyyəni seçin", choices = ferziyye_secim, width = "100%")
      ),
      card(card_header("Fərziyyə və nəticə"), card_body(uiOutput("f_metn"))),
      card(class = "qrafik-kart", full_screen = TRUE,
        card_header("Qrafik"),
        card_body(
          conditionalPanel("input.f_sec == 'f6'",
            radioButtons("f6_gorunus", NULL, choices = c("Qruplar üzrə" = "qrup", "Hər pasiyent (scatter)" = "noqte"), inline = TRUE)),
          plotlyOutput("f_qrafik", height = "380px")
        )
      ),
      card(card_header("R-in çıxışı: testin tam nəticəsi"), card_body(verbatimTextOutput("f_r_cixis"))),
      card(card_header("Bütün fərziyyələrin xülasəsi"), card_body(DTOutput("f_xulase", fill = FALSE)))
    )
  ),

  # 7. Proqnoz --------------------------------------------------------------
  nav_panel("Proqnoz",
    sehife(
      bolme("7", "2018 üçün proqnoz", "Model: lm(say ~ ay_no + factor(ay)). ay_no zamanı (trendi), factor(ay) hər ayın öz təsirini göstərir"),
      filtr_zolagi(col_widths = c(4, 4, 4),
        selectInput("pr_sira", "Nəyi proqnozlaşdıraq",
                    choices = c("Bütün vizitlər" = "vizit", "Ölçmə və analizlər" = "olcu", "65+ yaşlıların vizitləri" = "yasli")),
        radioButtons("pr_model", "Model",
                     choices = c("Trend + ayın təsiri (hesabatdakı model)" = "ay", "Yalnız trend" = "trend")),
        radioButtons("pr_yoxla", "Modeli harada yoxlayaq",
                     choices = c("2017-nin ilk 4 ayı" = "2017", "2016-nın 12 ayı (model 2011–2015 ilə)" = "2016"))
      ),
      layout_column_wrap(width = 1/4, fill = FALSE,
        value_box("2018 proqnozu", textOutput("pr_kpi_2018"), theme = "primary"),
        value_box("Modelin orta xətası", textOutput("pr_kpi_xeta"), theme = "primary"),
        value_box("Sadə üsulun xətası", textOutput("pr_kpi_baza"), p("keçən ilin eyni ayı"), theme = "secondary"),
        value_box("Trend: ayda", textOutput("pr_kpi_trend"), textOutput("pr_kpi_p"), theme = "secondary")
      ),
      qrafik_kart("Aylıq fakt və proqnoz (2018-in sonuna qədər)", plotlyOutput("pr_ay_qrafik", height = "380px"),
                  "Göy xətt: fakt (yanvar 2011 – aprel 2017), mərcan qırıq xətt: proqnoz. Bütün vizitlər sabitdir, ölçmələr yavaş, 65+ yaşlıların vizitləri isə aydın şəkildə artır."),
      qrafik_kart("İllik nəticə", plotlyOutput("pr_il_qrafik", height = "340px"),
                  "2017 = yanvar–aprel faktı + may–dekabr proqnozu."),
      card(card_header("Yoxlama: fakt və proqnoz"),
           card_body(DTOutput("pr_yoxla_tab", fill = FALSE)),
           card_footer(tags$b("Nə görürük: "), "Xəta = |fakt − proqnoz| / fakt. Modelin xətası 2%-dən azdır. Artım olan sırada (65+) model sadə üsuldan dəqiqdir, çünki sadə üsul artımı görmür."))
    )
  ),

  # 8. Haqqında -------------------------------------------------------------
  nav_panel("Haqqında",
    sehife(
      bolme("i", "Layihə haqqında", "DA202 yekun layihəsinin interaktiv hissəsi"),
      card(card_body(
        p("Bir poliklinikanın 7 illik sintetik məlumatı (Synthea) təhlil olunub. Əsas sual: ", tags$b("bu poliklinika nəyə hazır olmalıdır?")),
        h5("Məlumat"),
        tags$ul(
          tags$li(tags$b("patients:"), " 132 607 pasiyent (doğum və vəfat tarixi, cins)"),
          tags$li(tags$b("encounters:"), " 1,26 milyon vizit (tarix, növ, səbəb)"),
          tags$li(tags$b("observations:"), " 5,4 milyon ölçmə və analiz"),
          tags$li("Cədvəllər pasiyent və vizit nömrəsi ilə birləşdirilib (left_join).")
        ),
        h5("Metodlar"),
        tags$ul(
          tags$li("Təmizləmə: şəxsi məlumatların silinməsi, boşluqların NA ilə əvəzi, 158 166 təkrar sətrin silinməsi"),
          tags$li("Deskriptiv təhlil: dplyr, data.table, ggplot2"),
          tags$li("Fərziyyələr: t-test, korrelyasiya, xətti reqressiya, ANOVA və Tukey testi"),
          tags$li("Proqnoz: xətti reqressiya (trend + ayın təsiri), 2017 və 2016 üzrə yoxlama")
        ),
        h5("Məhdudiyyətlər"),
        tags$ul(class = "mb-0",
          tags$li("Məlumat sintetikdir: quruluş və metod etibarlıdır, klinik səviyyələr isə real deyil."),
          tags$li("Tapılan əlaqələr səbəb-nəticə deyil."),
          tags$li("Növbə, gözləmə vaxtı, həkim, şöbə və xərc məlumatı yoxdur.")
        )
      )),

      bolme("@", "Müəllif və əlaqə", "Sual və təklifləriniz üçün"),
      layout_columns(col_widths = c(6, 6), fill = FALSE,
        card(card_body(
          tags$img(src = "code_academy_logo.png", style = "max-width:200px;margin-bottom:16px"),
          p(tags$b("Sabrina Sadıxova"), br(), "Data Analitika, DA202 qrupu", br(), "Code Academy, 2026"),
          p(class = "text-muted small mb-0", "Alətlər: R, R Markdown, Shiny, bslib, dplyr, data.table, ggplot2, plotly, DT")
        )),
        card(card_body(class = "elaqe",
          tags$a(href = "https://www.linkedin.com/in/sabrina-sadikhova", target = "_blank", icon("linkedin", class = "fa-lg"), "linkedin.com/in/sabrina-sadikhova"),
          p(class = "text-muted small mt-3 mb-0", "Məlumat mənbəyi: Synthea sintetik pasiyent generatoru. Normalar: CDC NCHS. Tətbiq tədris məqsədi daşıyır.")
        ))
      )
    )
  ),

)

# ---------------------------------------------------------------------------
# Server: hesablamalar
# ---------------------------------------------------------------------------

server = function(input, output, session) {

  # Ana səhifənin düymələri: "Başla" və bölmələr siyahısı müvafiq taba keçir
  observeEvent(input$basla, nav_select("menu", "Ümumi baxış"))
  lapply(seq_along(bolmeler), function(i) {
    observeEvent(input[[paste0("get_", i)]], nav_select("menu", bolmeler[[i]]$id))
  })

  # 1. Ümumi baxış ----------------------------------------------------------
  output$umumi_il = renderPlotly({
    t = d$vizit |> group_by(il) |> summarise(vizit_sayi = sum(vizit_sayi)) |>
      mutate(status = ifelse(il %in% c(2010, 2017), "Natamam il", "Tam il"))
    p = ggplot(t, aes(x = factor(il), y = vizit_sayi, fill = status,
                      text = paste0(il, ": ", eded(vizit_sayi), " vizit"))) +
      geom_col(width = 0.65) +
      geom_text(aes(y = ust(vizit_sayi), label = eded(vizit_sayi)), size = 3.8) +
      scale_fill_manual(values = c("Tam il" = goy, "Natamam il" = boz)) +
      y_eded + labs(x = NULL, y = "Vizit sayı", fill = NULL) + tema_qrafik
    plotla(p)
  })

  output$umumi_nov = renderPlotly({
    t = d$vizit |> group_by(vizit_qrupu) |> summarise(vizit_sayi = sum(vizit_sayi)) |>
      mutate(pay = vizit_sayi / sum(vizit_sayi) * 100)
    p = ggplot(t, aes(x = reorder(vizit_qrupu, pay), y = pay,
                      text = paste0(vizit_qrupu, ": ", eded(vizit_sayi), " vizit (", faiz(pay), ")"))) +
      geom_col(fill = firuze, width = 0.65) +
      geom_text(aes(y = ust(pay, 0.09), label = faiz(pay)), size = 3.8) +
      coord_flip() + y_yatiq + labs(x = NULL, y = "Bütün vizitlərin faizi") + tema_yatiq
    plotla(p)
  })

  # 2. Vizitlər -------------------------------------------------------------
  # Filtr: bütün yaşlar (və ya cinslər) seçiləndə yaşı/cinsi məlum olmayan vizitlər də sayılır (260 naməlum pasiyent)
  v_secilmis = reactive({
    req(input$v_yas, input$v_cins, input$v_nov)
    t = d$vizit |> filter(il >= input$v_il[1], il <= input$v_il[2], vizit_qrupu %in% input$v_nov)
    if (length(input$v_yas) < length(yas_sira)) t = t |> filter(yas %in% input$v_yas)
    if (length(input$v_cins) < 2) t = t |> filter(cins %in% input$v_cins)
    t
  })

  v_ehali = reactive({
    d$ehali |> filter(il >= input$v_il[1], il <= input$v_il[2], yas %in% input$v_yas, cins %in% input$v_cins)
  })

  output$v_kpi_say = renderText(eded(sum(v_secilmis()$vizit_sayi)))
  output$v_kpi_pay = renderText(faiz(sum(v_secilmis()$vizit_sayi) / sum(d$vizit$vizit_sayi) * 100))
  output$v_kpi_100 = renderText({
    t = v_secilmis() |> filter(!is.na(yas), !is.na(cins))
    eded(sum(t$vizit_sayi) / sum(v_ehali()$ehali_sayi) * 100)
  })

  # Göstərici: vizit sayı və ya 100 nəfərə vizit; ehali verilən qruplaşdırma üzrə əhalidir
  v_deyer = function(t, ehali) {
    if (input$v_olcu == "say") t |> mutate(deyer = vizit_sayi)
    else left_join(t, ehali, by = intersect(names(t), names(ehali))) |> mutate(deyer = vizit_sayi / ehali_sayi * 100)
  }
  v_etiket = function() if (input$v_olcu == "say") "Vizit sayı" else "100 nəfərə vizit"

  output$v_il_qrafik = renderPlotly({
    t = v_secilmis() |> filter(input$v_olcu == "say" | (!is.na(yas) & !is.na(cins))) |> group_by(il) |> summarise(vizit_sayi = sum(vizit_sayi))
    t = v_deyer(t, v_ehali() |> group_by(il) |> summarise(ehali_sayi = sum(ehali_sayi)))
    p = ggplot(t, aes(x = factor(il), y = deyer, text = paste0(il, ": ", eded(deyer)))) +
      geom_col(fill = ifelse(t$il %in% c(2010, 2017), boz, goy), width = 0.6) +
      geom_text(aes(y = ust(deyer), label = eded(deyer)), size = 3.8) +
      y_eded + labs(x = NULL, y = v_etiket()) + tema_qrafik
    plotla(p)
  })

  output$v_ay_qrafik = renderPlotly({
    t = v_secilmis() |> group_by(ay) |> summarise(vizit_sayi = sum(vizit_sayi))
    p = ggplot(t, aes(x = factor(ay, levels = 1:12, labels = ay_adlari), y = vizit_sayi,
                      text = paste0(ay_adlari[ay], ": ", eded(vizit_sayi), " vizit"))) +
      geom_col(fill = ifelse(t$ay == 2, boz, firuze), width = 0.6) +
      geom_text(aes(y = ust(vizit_sayi), label = paste0(round(vizit_sayi / 1000), " min")), size = 3.6) +
      y_eded + labs(x = NULL, y = "Vizit sayı") + tema_qrafik
    plotla(p)
  })

  output$v_yas_qrafik = renderPlotly({
    t = v_secilmis() |> filter(!is.na(yas)) |> group_by(yas) |> summarise(vizit_sayi = sum(vizit_sayi))
    t = v_deyer(t, v_ehali() |> group_by(yas) |> summarise(ehali_sayi = sum(ehali_sayi)))
    p = ggplot(t, aes(x = yas, y = deyer, text = paste0(yas, ": ", eded(deyer)))) +
      geom_col(fill = goy, width = 0.55) +
      geom_text(aes(y = ust(deyer), label = eded(deyer)), size = 3.8) +
      y_eded + labs(x = NULL, y = v_etiket()) + tema_qrafik
    plotla(p)
  })

  output$v_nov_qrafik = renderPlotly({
    t = v_secilmis() |> group_by(vizit_qrupu) |> summarise(vizit_sayi = sum(vizit_sayi)) |> mutate(pay = vizit_sayi / sum(vizit_sayi) * 100)
    p = ggplot(t, aes(x = reorder(vizit_qrupu, pay), y = pay, text = paste0(vizit_qrupu, ": ", eded(vizit_sayi), " vizit"))) +
      geom_col(fill = firuze, width = 0.65) +
      geom_text(aes(y = ust(pay, 0.09), label = faiz(pay)), size = 3.8) +
      coord_flip() + y_yatiq + labs(x = NULL, y = "Seçilmiş vizitlərin faizi") + tema_yatiq
    plotla(p)
  })

  output$v_gun_qrafik = renderPlotly({
    t = v_secilmis() |> group_by(gun) |> summarise(vizit_sayi = sum(vizit_sayi)) |> mutate(pay = vizit_sayi / sum(vizit_sayi) * 100)
    p = ggplot(t, aes(x = factor(gun, levels = 1:7, labels = gun_adlari), y = pay,
                      text = paste0(gun_adlari[gun], ": ", eded(vizit_sayi), " vizit"))) +
      geom_col(fill = ifelse(t$gun >= 6, mercan, firuze), width = 0.55) +
      geom_text(aes(y = ust(pay), label = faiz(pay)), size = 3.8) +
      y_yer + labs(x = NULL, y = "Vizitlərin faizi") + tema_qrafik
    plotla(p)
  })

  output$v_yukle = downloadHandler(
    filename = function() paste0("vizitler_", input$v_il[1], "_", input$v_il[2], ".csv"),
    content = function(fayl) {
      t = v_secilmis() |> group_by(il, ay, yas, cins, vizit_qrupu) |> summarise(vizit_sayi = sum(vizit_sayi), .groups = "drop")
      fwrite(t, fayl, bom = TRUE)
    }
  )

  # 3. Pasiyentlər ----------------------------------------------------------
  output$p_piramida = renderPlotly({
    t = d$sag |> mutate(deyer = ifelse(cins == "Kişi", -pasiyent_sayi, pasiyent_sayi))
    p = ggplot(t, aes(x = yas, y = deyer, fill = cins, text = paste0(cins, ", ", yas, ": ", eded(pasiyent_sayi)))) +
      geom_col(width = 0.7) +
      geom_text(aes(y = deyer + sign(deyer) * 2900, label = eded(pasiyent_sayi)), size = 3.8) +
      scale_y_continuous(labels = function(x) eded(abs(x)), limits = c(-19000, 19000)) +
      scale_fill_manual(values = c("Kişi" = goy, "Qadın" = firuze)) +
      coord_flip() + labs(x = NULL, y = "←  Kişi        Qadın  →", fill = NULL) + tema_yatiq + theme(legend.position = "none")
    plotla(p)
  })

  output$p_olum_il = renderPlotly({
    t = d$olum |> filter(il >= 2011, input$p_cins == "Hamısı" | cins == input$p_cins) |> group_by(il) |> summarise(olum_sayi = sum(olum_sayi))
    p = ggplot(t, aes(x = factor(il), y = olum_sayi, text = paste0(il, ": ", eded(olum_sayi), " vəfat"))) +
      geom_col(fill = ifelse(t$il == 2017, boz, qirmizi), width = 0.6) +
      geom_text(aes(y = ust(olum_sayi), label = eded(olum_sayi)), size = 3.8) +
      y_eded + labs(x = NULL, y = "Vəfat sayı") + tema_qrafik
    plotla(p)
  })

  output$p_olum_yas = renderPlotly({
    t = d$olum |> group_by(yas_qrup, cins) |> summarise(olum_sayi = sum(olum_sayi), .groups = "drop")
    p = ggplot(t, aes(x = yas_qrup, y = olum_sayi, fill = cins, text = paste0(cins, ", ", yas_qrup, ": ", eded(olum_sayi)))) +
      geom_col(position = position_dodge(width = 0.8), width = 0.75) +
      geom_text(aes(y = ust(olum_sayi), label = eded(olum_sayi)), position = position_dodge(width = 0.8), size = 3.4) +
      scale_fill_manual(values = c("Kişi" = goy, "Qadın" = firuze)) +
      y_eded + labs(x = NULL, y = "Vəfat sayı", fill = NULL) + tema_qrafik
    plotla(p)
  })

  output$p_olum_orta = renderPlotly({
    t = d$ferziyye$f5
    p = ggplot(t, aes(x = cins, y = orta_yas, fill = cins, text = paste0(cins, ": ", onluq(orta_yas), " yaş (", eded(pasiyent_sayi), " nəfər)"))) +
      geom_col(width = 0.45) +
      geom_text(aes(y = ust(orta_yas), label = onluq(orta_yas)), size = 5) +
      scale_fill_manual(values = c("Kişi" = goy, "Qadın" = firuze)) +
      y_yer + labs(x = NULL, y = "Orta vəfat yaşı", fill = NULL) + tema_qrafik + theme(legend.position = "none")
    plotla(p)
  })

  # 4. Səbəblər -------------------------------------------------------------
  s_secilmis = reactive({
    req(input$s_yas, input$s_cins)
    t = d$sebeb |> filter(il >= input$s_il[1], il <= input$s_il[2])
    if (length(input$s_yas) < length(yas_sira)) t = t |> filter(yas %in% input$s_yas)
    if (length(input$s_cins) < 2) t = t |> filter(cins %in% input$s_cins)
    t
  })

  output$s_kpi_say = renderText(eded(sum(s_secilmis()$vizit_sayi)))
  output$s_kpi_birinci = renderText({
    t = s_secilmis() |> group_by(sebeb_adi) |> summarise(n = sum(vizit_sayi)) |> arrange(desc(n))
    if (nrow(t) == 0) "—" else paste0(t$sebeb_adi[1], " (", faiz(t$n[1] / sum(t$n) * 100), ")")
  })

  output$s_qrup = renderPlotly({
    t = s_secilmis() |> group_by(sebeb_qrupu) |> summarise(vizit_sayi = sum(vizit_sayi)) |> mutate(pay = vizit_sayi / sum(vizit_sayi) * 100)
    p = ggplot(t, aes(x = reorder(sebeb_qrupu, pay), y = pay, text = paste0(sebeb_qrupu, ": ", eded(vizit_sayi), " vizit"))) +
      geom_col(fill = goy, width = 0.65) +
      geom_text(aes(y = ust(pay, 0.09), label = faiz(pay)), size = 3.8) +
      coord_flip() + y_yatiq + labs(x = NULL, y = "Səbəbi yazılmış vizitlərin faizi") + tema_yatiq
    plotla(p)
  })

  output$s_top_qrafik = renderPlotly({
    t = s_secilmis() |> group_by(sebeb_adi) |> summarise(vizit_sayi = sum(vizit_sayi)) |>
      mutate(pay = vizit_sayi / sum(vizit_sayi) * 100) |> arrange(desc(vizit_sayi)) |> head(input$s_top)
    p = ggplot(t, aes(x = reorder(sebeb_adi, pay), y = pay, text = paste0(sebeb_adi, ": ", eded(vizit_sayi), " vizit"))) +
      geom_col(fill = mercan, width = 0.65) +
      geom_text(aes(y = ust(pay, 0.09), label = faiz(pay)), size = 3.8) +
      coord_flip() + y_yatiq + labs(x = NULL, y = "Səbəbi yazılmış vizitlərin faizi") + tema_yatiq
    plotla(p)
  })

  # 5. Anomaliyalar ---------------------------------------------------------
  output$a_cedvel_tab = renderDT({
    t = d$anomaliya
    if (input$a_cedvel != "Hamısı") t = t |> filter(cedvel == input$a_cedvel)
    t = t |> mutate(say = eded(say))
    datatable(t, rownames = FALSE, colnames = c("Cədvəl", "Problem", "Say", "Nə etdik"),
              options = list(pageLength = 10, dom = "ftip",
                             language = list(search = "Axtar:", info = "_TOTAL_ problemdən _START_–_END_",
                                             paginate = list(previous = "Əvvəlki", `next` = "Növbəti"))))
  })

  output$a_norma_qrafik = renderPlotly({
    t = d$norma |> filter(gosterici == input$a_norma)
    t$qrup = factor(t$qrup, levels = unique(t$qrup))
    yatiq = input$a_norma == "100 nəfərə illik vizit"
    p = ggplot(t, aes(x = qrup, y = deyer, fill = menbe, text = paste0(menbe, ", ", qrup, ": ", onluq(deyer)))) +
      geom_col(position = position_dodge(width = 0.8), width = 0.75) +
      geom_text(aes(y = ust(deyer, if (yatiq) 0.08 else 0.06), label = onluq(deyer)), position = position_dodge(width = 0.8), size = 3.6) +
      scale_fill_manual(values = c("Bizim məlumat" = goy, "Real norma (CDC)" = boz)) +
      labs(x = NULL, y = input$a_norma, fill = NULL)
    p = if (yatiq) p + coord_flip() + y_yatiq + tema_yatiq else p + y_yer + tema_qrafik
    plotla(p)
  })

  output$a_bagirsaq = renderPlotly({
    t = d$bagirsaq
    p = ggplot(t, aes(x = factor(vizit_yasi), y = vizit_sayi, fill = qrup, text = paste0(vizit_yasi, " yaş: ", vizit_sayi, " vizit"))) +
      geom_col(width = 0.7) +
      geom_text(aes(y = ust(vizit_sayi, 0.05), label = vizit_sayi), size = 3.2) +
      scale_fill_manual(values = c("51, 56, 61, 66, 71 yaş" = qirmizi, "Digər yaşlar" = boz)) +
      y_yer + labs(x = "Vizit anındakı yaş", y = "Vizit sayı", fill = NULL) + tema_qrafik
    plotla(p)
  })

  # 6. Fərziyyələr ----------------------------------------------------------
  # p-dəyər və qərar hesabatın xülasə cədvəlindən (t69) götürülür
  f_no = reactive(as.integer(sub("f", "", input$f_sec)))

  output$f_metn = renderUI({
    f = ferziyyeler[[input$f_sec]]
    x = d$ferziyye$cedvel[f_no(), ]
    imtina = x$qerar == "H0-dan imtina edirik"
    p_metn = sub("p = <", "p <", paste0("p = ", sub(".", ",", x$p_deyer, fixed = TRUE)))
    tagList(
      layout_columns(col_widths = c(6, 6), fill = FALSE,
        div(
          p(tags$b("Üsul: "), f$usul),
          p(tags$b("H0: "), f$h0),
          p(class = "mb-0", tags$b("H1: "), f$h1)
        ),
        div(
          p(span(class = paste("badge fs-6", if (imtina) "bg-primary" else "bg-success"), p_metn), " ", tags$b(x$qerar)),
          p(class = "mb-0", f$serh)
        )
      )
    )
  })

  output$f_qrafik = renderPlotly({
    fz = d$ferziyye
    sutun = function(t, x, y, etiket, ybasliq, rengler = c(goy, mercan)) {
      t$x = t[[x]]; t$y = t[[y]]
      ggplot(t, aes(x = x, y = y, fill = x, text = paste0(x, ": ", etiket(y)))) +
        geom_col(width = 0.5) +
        geom_text(aes(y = ust(y, 0.08), label = etiket(y)), size = 5) +
        scale_fill_manual(values = rengler) +
        y_yer + labs(x = NULL, y = ybasliq) + tema_qrafik + theme(legend.position = "none")
    }
    p = switch(input$f_sec,
      f1 = sutun(fz$f1, "cins", "faiz", faiz, "Profilaktikadan keçənlər, %", c(goy, firuze)),
      f2 = sutun(fz$f2, "astma", "tecili_faiz", faiz, "Ən azı 1 təcili vizit, %", c(mercan, goy)),
      f3 = sutun(fz$f3, "asililiq", "tecili_faiz", faiz, "Ən azı 1 təcili vizit, %", c(goy, mercan)),
      f4 = sutun(fz$f4, "qrup", "orta_vizit", function(v) onluq(v, 2), "Bir nəfərə illik vizit", c(mercan, goy)),
      f5 = sutun(fz$f5, "cins", "orta_yas", onluq, "Orta vəfat yaşı", c(goy, firuze)),
      f6 = if (input$f6_gorunus == "qrup") {
        t = fz$f6
        ggplot(t, aes(x = tg_q, y = orta_hdl, group = 1, text = paste0("Triqliserid ", tg_q, ": orta HDL ", onluq(orta_hdl), ", ", eded(pasiyent_sayi), " nəfər"))) +
          geom_line(color = goy, linewidth = 1) + geom_point(color = goy, size = 3) +
          geom_text(aes(y = orta_hdl + 7, label = onluq(orta_hdl)), size = 4.2) +
          scale_y_continuous(limits = c(0, 90)) +
          labs(x = "Triqliserid qrupu (mg/dL)", y = "Orta HDL (mg/dL)") + tema_qrafik
      } else {
        ggplot(fz$f6_noqte, aes(x = triqliserid, y = hdl, text = paste0("Triqliserid ", triqliserid, ", HDL ", hdl))) +
          geom_point(alpha = 0.08, color = goy) +
          geom_smooth(aes(group = 1), method = "lm", color = qirmizi, se = FALSE) +
          labs(x = "Triqliserid (mg/dL)", y = "HDL (mg/dL)") + tema_qrafik
      },
      f7 = sutun(fz$f7 |> mutate(yas_qrup = sub("^\\d\\. ", "", yas_qrup)), "yas_qrup", "orta_vizit", function(v) onluq(v, 2),
                 "Bir nəfərə illik vizit", c(mercan, goy, boz, boz, boz))
    )
    plotla(p)
  })

  output$f_r_cixis = renderPrint({
    fz = d$ferziyye
    switch(input$f_sec,
      f1 = fz$test$f1, f2 = fz$test$f2, f3 = fz$test$f3, f4 = fz$test$f4, f5 = fz$test$f5,
      f6 = { cat("Korrelyasiya: r =", round(fz$f6_r, 3), "\n\n"); fz$f6_xulase },
      f7 = { print(fz$f7_xulase); cat("\n"); fz$f7_tukey })
  })

  output$f_xulase = renderDT({
    datatable(d$ferziyye$cedvel, rownames = FALSE, colnames = c("Fərziyyə", "Üsul", "p-dəyər", "Qərar", "Nə gördük"),
              options = list(dom = "t", pageLength = 7, ordering = FALSE))
  })

  # 7. Proqnoz --------------------------------------------------------------
  # Hesabatdakı kimi: model 2011-2016 üzrə qurulur, 2017-nin ilk 4 ayında yoxlanılır
  pr = reactive({
    s = d$proqnoz[[input$pr_sira]]
    formul = if (input$pr_model == "ay") say ~ ay_no + factor(ay) else say ~ ay_no
    telim = s |> filter(il <= 2016)
    model = lm(formul, data = telim)

    # Yoxlama: ya 2017-nin ilk 4 ayı (model 2011-2016), ya da 2016-nın 12 ayı (model 2011-2015)
    if (input$pr_yoxla == "2017") {
      yox = s |> filter(il == 2017) |> mutate(proqnoz = round(predict(model, newdata = s |> filter(il == 2017))))
      baza = s |> filter(il == 2016) |> select(ay, baza = say)
    } else {
      model15 = lm(formul, data = s |> filter(il <= 2015))
      yox = s |> filter(il == 2016) |> mutate(proqnoz = round(predict(model15, newdata = s |> filter(il == 2016))))
      baza = s |> filter(il == 2015) |> select(ay, baza = say)
    }
    yox = left_join(yox, baza, by = "ay") |>
      mutate(xeta = abs(say - proqnoz) / say * 100, xeta_baza = abs(say - baza) / say * 100)

    # Gələcək aylar: 2017-nin mayından 2018-in sonuna qədər
    gelecek = data.table(il = c(rep(2017, 8), rep(2018, 12)), ay = c(5:12, 1:12))
    gelecek[, ay_no := (il - 2011) * 12 + ay]
    gelecek[, say := round(predict(model, newdata = gelecek))]

    list(seri = s, model = model, yox = yox, gelecek = gelecek)
  })

  output$pr_kpi_2018 = renderText(eded(sum(pr()$gelecek$say[pr()$gelecek$il == 2018])))
  output$pr_kpi_xeta = renderText(faiz(mean(pr()$yox$xeta), 2))
  output$pr_kpi_baza = renderText(faiz(mean(pr()$yox$xeta_baza), 2))
  output$pr_kpi_trend = renderText({
    b = coef(pr()$model)["ay_no"]
    paste0(ifelse(b >= 0, "+", "−"), onluq(abs(b), 1))
  })
  output$pr_kpi_p = renderText({
    p = summary(pr()$model)$coefficients["ay_no", 4]
    paste0(p_yaz(p), if (p < 0.05) " · artım əhəmiyyətlidir" else " · trend yoxdur")
  })

  output$pr_ay_qrafik = renderPlotly({
    x = pr()
    fakt = x$seri |> mutate(tarix = as.Date(paste(il, ay, 1, sep = "-")), tip = "Fakt")
    prog = x$gelecek |> mutate(tarix = as.Date(paste(il, ay, 1, sep = "-")), tip = "Proqnoz")
    # Xətlər bir-birinə bağlı görünsün deyə proqnoz xətti son fakt ayından başlayır
    prog = rbind(fakt |> filter(tarix == max(tarix)) |> mutate(tip = "Proqnoz") |> select(tarix, say, tip), prog |> select(tarix, say, tip))
    t = rbind(fakt |> select(tarix, say, tip), prog)
    p = ggplot(t, aes(x = tarix, y = say, color = tip, linetype = tip, group = tip, text = paste0(format(tarix, "%m.%Y"), ": ", eded(say)))) +
      geom_line(linewidth = 0.9) + geom_point(size = 1.4) +
      scale_color_manual(values = c("Fakt" = goy, "Proqnoz" = mercan)) +
      scale_linetype_manual(values = c("Fakt" = "solid", "Proqnoz" = "dashed")) +
      expand_limits(y = 0) + scale_y_continuous(labels = eded) +
      labs(x = NULL, y = "Aylıq say", color = NULL, linetype = NULL) + tema_qrafik
    plotla(p)
  })

  output$pr_il_qrafik = renderPlotly({
    x = pr()
    illik = x$seri |> filter(il <= 2016) |> group_by(il) |> summarise(say = sum(say)) |> mutate(tip = "Fakt")
    il17 = sum(x$seri$say[x$seri$il == 2017]) + sum(x$gelecek$say[x$gelecek$il == 2017])
    t = rbind(illik, data.frame(il = c(2017, 2018), say = c(il17, sum(x$gelecek$say[x$gelecek$il == 2018])), tip = c("Fakt + proqnoz", "Proqnoz")))
    p = ggplot(t, aes(x = factor(il), y = say, fill = tip, text = paste0(il, ": ", eded(say)))) +
      geom_col(width = 0.6) +
      geom_text(aes(y = ust(say), label = eded(say)), size = 3.6) +
      scale_fill_manual(values = c("Fakt" = goy, "Fakt + proqnoz" = boz, "Proqnoz" = mercan)) +
      y_eded + labs(x = NULL, y = "İllik say", fill = NULL) + tema_qrafik
    plotla(p)
  })

  output$pr_yoxla_tab = renderDT({
    t = pr()$yox |> transmute(Ay = paste0(ay_adlari[ay], " ", il), Fakt = eded(say), Proqnoz = eded(proqnoz),
                              `Xəta` = faiz(xeta, 2), `Sadə üsulun xətası` = faiz(xeta_baza, 2))
    datatable(t, rownames = FALSE, options = list(dom = "t", pageLength = 12, ordering = FALSE))
  })
}

shinyApp(ui, server)
