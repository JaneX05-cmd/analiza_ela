# W1–W6 · Projekt „Co powie nam ELA?”
# Otwórz projekt RStudio, uruchom skrypt 01, a następnie ten plik.
# Ten plik wywołuje 02 automatycznie.
library(data.table)
library(dplyr)
library(ggplot2)
library(tidyr)
library(sf)
library(scales)

# USTAWIENIA WYGLĄDU ------------------------------------------------------
# Rozmiary PNG w cm. Legenda: "top", "bottom", "left", "right" albo "none".
# Wyrównanie tekstu: 0 = lewo, 0.5 = środek, 1 = prawo.
uklad <- data.frame(
  wykres = paste0("W", 1:6),
  szerokosc = c(23, 24, 27, 27, 22, 22),
  wysokosc = c(14, 12, 15, 16, 12, 12),
  legenda = c("top", "bottom", "top", "bottom", "none", "bottom"),
  tytul = rep(0.5, 6),
  podtytul = rep(0.5, 6),
  podpis = rep(0.5, 6)
)
wiersze_legendy_w1 <- 1
kolumny_legendy_w2 <- 2
wiersze_legendy_w3 <- 1
wiersze_legendy_w6 <- 1
kolumny_map_w4 <- 2
wskaznik_w4 <- "WWZ"  # dostępne: "WWZ", "WWB", "PLN"
# W4, kolory dla wyniku ujemnego, zera i wyniku dodatniego.
kolory_wwz_w4 <- c(ponizej = "#963F39", zero = "#FAF6E8", powyzej = "#28765A")
krok_legendy_w4 <- 20
lata_na_osi_w3 <- 2014:2024
podzialka_w6 <- seq(1, 1.6, by = 0.2)
odsuniecie_etykiet_w1 <- c(grupy = -0.75, Polska = 1.7)
odsuniecie_etykiet_w6 <- -1.05
jasnosc_tla_w3 <- 0.35  # krycie wyróżnienia 2023–2024; 0 usuwa tło
pokaz_w_plots <- TRUE
# FALSE: grafiki do plakatu z tytułami; opisy dodaj w PowerPoincie.
# TRUE: wykresy z pełnymi opisami do samodzielnego użycia.
opisy_w_png <- FALSE
katalog_wynikow <- file.path("charts/actual_charts")

motyw <- theme_minimal(base_size = 12) +
  theme(legend.location = "plot", legend.justification = "center",
        panel.grid.minor = element_blank(),
        plot.title.position = "plot", plot.caption.position = "plot",
        plot.margin = margin(12, 14, 12, 14))

dopasuj_uklad <- function(wykres, id) {
  ustaw <- uklad[uklad$wykres == id, ]
  wykres + theme(
    legend.position = ustaw$legenda,
    plot.title = element_text(face = "bold", hjust = ustaw$tytul),
    plot.subtitle = element_text(hjust = ustaw$podtytul),
    plot.caption = element_text(hjust = ustaw$podpis)
  )
}

wczytaj_analize <- function() {
  # W obecnym 02 są też robocze wykresy. Pomijamy ich podgląd i zapis.
  ustawienia <- new.env(parent = globalenv())
  ustawienia$ggsave <- function(...) invisible(NULL)
  ustawienia$print <- function(x, ...) {
    if (!inherits(x, "ggplot")) base::print(x, ...)
    invisible(x)
  }
  analiza <- new.env(parent = ustawienia)
  poprzedni_motyw <- theme_get()
  on.exit(theme_set(poprzedni_motyw))
  source("data_analysis_02/02_analiza_danych.R", local = analiza, encoding = "UTF-8")
  analiza
}

analiza <- wczytaj_analize()
sciezka <- analiza$sciezka
roczniki <- analiza$roczniki
w2_dane <- analiza$w2_dane
w2_dane$grupa <- factor(w2_dane$grupa, levels = c("informatyczna", "techniczna"))
strefy <- analiza$strefy_poziomy

kolory <- c(informatyczna = "#235A91", techniczna = "#B84B14", Polska = "#737373")
etykiety <- c(informatyczna = "Kierunki informatyczne",
              techniczna = "Automatyka, robotyka i mechatronika",
              Polska = "Absolwenci w Polsce")
liczba <- label_number(decimal.mark = ",")
wwz_etykieta <- label_number(accuracy = 0.01, decimal.mark = ",")
procent <- label_number(decimal.mark = ",", suffix = "%")
skala_grup <- scale_colour_manual(values = kolory, breaks = names(kolory),
                                   labels = etykiety, name = NULL)

# W1. Ścieżka zarobków przez pięć lat.
w1 <- ggplot(sciezka, aes(rok, wwz, colour = grupa)) +
  geom_hline(yintercept = 1, linetype = "dashed", colour = "grey65") +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2.5) +
  geom_text(aes(label = wwz_etykieta(wwz),
                vjust = ifelse(grupa == "Polska", odsuniecie_etykiet_w1[["Polska"]],
                               odsuniecie_etykiet_w1[["grupy"]])),
            size = 3.2, show.legend = FALSE) +
  skala_grup +
  scale_x_continuous(breaks = 1:5) +
  scale_y_continuous(labels = liczba, expand = expansion(mult = c(0.10, 0.13))) +
  guides(colour = guide_legend(nrow = wiersze_legendy_w1, byrow = TRUE)) +
  labs(title = "Zarobki w ciągu pięciu lat od skończenia studiów",
       subtitle = "Studia II stopnia, roczniki 2014–2020",
       x = "Rok po dyplomie", y = "WWZ (średnia ważona)",
       caption = "WWZ równy 1 odpowiada przeciętnym zarobkom w powiecie zamieszkania.") +
  motyw

# W2. Zarobki i ryzyko bezrobocia.
kolory_stref <- setNames(c("#28765A", "#A9CFC0", "#D4DCE5", "#F2C078"), strefy)
w2_dane$etykieta <- ifelse(w2_dane$proc_absolwentow >= 5,
                           label_number(accuracy = 1, suffix = "%",
                                        decimal.mark = ",")(w2_dane$proc_absolwentow), "")
w2_dane$tekst <- ifelse(w2_dane$strefa == strefy[1], "white", "#1F2937")
prog <- label_number(accuracy = 0.1, suffix = "%", decimal.mark = ",")(analiza$bezr_pl)

w2 <- ggplot(w2_dane, aes(proc_absolwentow, grupa, fill = strefa)) +
  geom_col(width = 0.6, colour = "white") +
  geom_text(aes(label = etykieta, colour = tekst),
            position = position_stack(vjust = 0.5), size = 3.6) +
  scale_colour_identity() +
  scale_fill_manual(values = kolory_stref, breaks = strefy,
                    labels = c("WWZ ≥ 1, niskie ryzyko", "WWZ ≥ 1, wyższe ryzyko",
                               "WWZ < 1, niskie ryzyko", "WWZ < 1, wyższe ryzyko"),
                    drop = FALSE, name = NULL) +
  facet_wrap(vars(grupa), ncol = 1, scales = "free_y",
             labeller = as_labeller(etykiety)) +
  scale_x_continuous(breaks = seq(0, 100, 25), labels = procent,
                     expand = expansion(mult = 0.015)) +
  guides(fill = guide_legend(ncol = kolumny_legendy_w2, byrow = TRUE)) +
  labs(title = "Zarobki i ryzyko bezrobocia po skończeniu studiów",
       subtitle = paste0("Pierwszy rok po dyplomie. Niskie ryzyko oznacza wynik poniżej ", prog, "."),
       x = "Udział absolwentów", y = NULL,
       caption = "Kategorię przypisano według zagregowanych wyników kierunku na uczelni.") +
  motyw +
  theme(axis.text.y = element_blank(), panel.grid.major.y = element_blank(),
        strip.text = element_text(face = "bold", size = 10))

# W3. Start zawodowy kolejnych roczników.
roznica <- function(rocznik) {
  wartosci <- setNames(roczniki$wwz_p1[roczniki$P_ROKDYP == rocznik],
                        roczniki$grupa[roczniki$P_ROKDYP == rocznik])
  wartosci[["informatyczna"]] - wartosci[["techniczna"]]
}
opis_zmiany <- paste0("Różnica WWZ zmalała z ", wwz_etykieta(roznica(2022)),
                      " do ", wwz_etykieta(roznica(2024)), " między rocznikami 2022 i 2024.")

zakres_w3 <- range(roczniki$P_ROKDYP, na.rm = TRUE) + c(-0.5, 0.5)
w3 <- ggplot(roczniki, aes(P_ROKDYP, wwz_p1, colour = grupa)) +
  annotate("rect", xmin = 2022.5, xmax = Inf, ymin = -Inf, ymax = Inf,
           fill = "#B7CAE2", alpha = jasnosc_tla_w3) +
  geom_hline(yintercept = 1, linetype = "dashed", colour = "grey65") +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2.5) +
  skala_grup +
  scale_x_continuous(breaks = lata_na_osi_w3, limits = zakres_w3,
                     expand = expansion(mult = 0)) +
  scale_y_continuous(labels = liczba) +
  guides(colour = guide_legend(nrow = wiersze_legendy_w3, byrow = TRUE)) +
  labs(title = "Spadek przewagi płacowej informatyki",
       subtitle = opis_zmiany, x = "Rocznik dyplomu",
       y = "WWZ w 1. roku po dyplomie") +
  motyw

dane <- fread("cleaned_data/dane_kierunki.csv", sep = ";", dec = ",",
              encoding = "UTF-8", colClasses = list(character = "P_POZIOM")) |>
  filter(P_POZIOM == "2")
regiony <- fread("cleaned_data/zarobki_wojewodztwa.csv", sep = ";", dec = ",",
                 encoding = "UTF-8")

# W5. Rozkład wyników uczelni w każdej grupie kierunków.
# Średnia uczelni ważona liczbą absolwentów ujętych w ZUS.
uczelnie <- dane |>
  filter(is.finite(P_WWZ_P1), is.finite(P_N_WZUS), P_N_WZUS > 0,
         !is.na(P_NAZWA_UCZELNI), nzchar(P_NAZWA_UCZELNI)) |>
  group_by(grupa_kierunku, P_NAZWA_UCZELNI) |>
  summarise(wwz_uczelni = weighted.mean(P_WWZ_P1, P_N_WZUS), .groups = "drop") |>
  mutate(grupa_kierunku = factor(grupa_kierunku, levels = rev(names(etykiety))))

w5_stat <- uczelnie |>
  group_by(grupa_kierunku) |>
  summarise(uczelnie = n(), mediana = median(wwz_uczelni), .groups = "drop")
print(w5_stat)
skroty_uczelni <- c(informatyczna = "Kierunki\ninformatyczne",
                    techniczna = "Automatyka, robotyka\ni mechatronika")
etykiety_uczelni <- setNames(
  paste0(skroty_uczelni[as.character(w5_stat$grupa_kierunku)], "\n", w5_stat$uczelnie, " uczelni"),
  as.character(w5_stat$grupa_kierunku)
)

w5 <- ggplot(uczelnie, aes(wwz_uczelni, grupa_kierunku, colour = grupa_kierunku)) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey55") +
  geom_boxplot(width = 0.36, coef = 1.5, staplewidth = 0.5,
               outlier.shape = 16, outlier.size = 2,
               fill = "white", linewidth = 0.65) +
  geom_text(data = w5_stat, aes(x = mediana, label = wwz_etykieta(mediana)),
            nudge_y = 0.23, vjust = 0, size = 3.5, show.legend = FALSE) +
  scale_colour_manual(values = kolory, guide = "none") +
  scale_y_discrete(labels = etykiety_uczelni) +
  scale_x_continuous(limits = function(x) c(min(0.6, x[1]), max(1.8, x[2])),
                     breaks = seq(0.6, 1.8, by = 0.2), labels = liczba,
                     expand = expansion(mult = 0)) +
  labs(title = "Jak różnią się wyniki uczelni?",
       subtitle = "Pierwszy rok po dyplomie · studia II stopnia · roczniki 2014–2024",
       x = "Względne zarobki (WWZ)", y = NULL,
       caption = paste0("Linia w pudełku oznacza medianę. Wąsy sięgają do skrajnych wyników\n",
                        "w granicach 1,5 rozstępu międzykwartylowego od pudełka. ",
                        "Punkty oznaczają wartości odstające.")) +
  motyw + theme(panel.grid.major.y = element_blank(),
                axis.title.x = element_text(hjust = 0.5))

# W6. Mediany dla tego samego zestawu programów i roczników w obrębie grupy.
# Dane bez końcówki _P1 obejmują cały dostępny okres po dyplomie.
doswiadczenie <- dane |>
  filter(is.finite(P_WWZ_NDOSW), is.finite(P_WWZ_DOSW)) |>
  group_by(grupa_kierunku) |>
  summarise(bez = median(P_WWZ_NDOSW), z = median(P_WWZ_DOSW),
            grupy = n(), .groups = "drop") |>
  mutate(grupa_kierunku = factor(grupa_kierunku, levels = c("techniczna", "informatyczna")))
print(doswiadczenie)
w6_punkty <- doswiadczenie |>
  pivot_longer(c(bez, z), names_to = "doswiadczenie", values_to = "wartosc")

w6 <- ggplot(doswiadczenie, aes(y = grupa_kierunku)) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey55") +
  geom_segment(aes(x = bez, xend = z, yend = grupa_kierunku),
               linewidth = 1.15, colour = "#A5B6C7") +
  geom_point(data = w6_punkty, aes(x = wartosc, colour = doswiadczenie), size = 4) +
  geom_text(data = w6_punkty, aes(x = wartosc, label = wwz_etykieta(wartosc)),
            vjust = odsuniecie_etykiet_w6, size = 3.5) +
  scale_colour_manual(values = c(bez = "#667788", z = "#235A91"),
                      breaks = c("bez", "z"),
                      labels = c("Bez doświadczenia", "Z doświadczeniem"), name = NULL) +
  guides(colour = guide_legend(nrow = wiersze_legendy_w6, byrow = TRUE)) +
  scale_y_discrete(labels = c(informatyczna = "Kierunki\ninformatyczne",
                              techniczna = "Automatyka,\nrobotyka,\nmechatronika")) +
  expand_limits(x = podzialka_w6) +
  scale_x_continuous(breaks = podzialka_w6, labels = liczba,
                     expand = expansion(mult = 0.05)) +
  labs(title = "Zarobki a doświadczenie przed dyplomem",
       subtitle = "Studia II stopnia · cały dostępny okres po dyplomie",
       x = "Względne zarobki (mediana WWZ)", y = NULL,
       caption = paste0("Porównano te same grupy program–rocznik w obu kategoriach doświadczenia.\n",
                        "Wcześniejsza praca mogła przypadać przed studiami lub w ich trakcie.")) +
  motyw + theme(panel.grid.major.y = element_blank(),
                axis.title.x = element_text(hjust = 0.5))

# W4. Granice NUTS 2 z GISCO. PL91 i PL92 po połączeniu dają mazowieckie.
# Pierwsze uruchomienie pobiera GeoJSON do source_data, a kolejne czytają kopię.
granice_plik <- file.path("source_data", "NUTS_RG_03M_2024_4326_LEVL_2.geojson")
if (!file.exists(granice_plik)) {
  url <- paste0("https://gisco-services.ec.europa.eu/distribution/v2/nuts/geojson/",
                basename(granice_plik))
  pobrany <- tempfile(fileext = ".geojson")
  download.file(url, pobrany, mode = "wb", quiet = TRUE)
  if (!file.copy(pobrany, granice_plik)) stop("Nie udało się zapisać granic w source_data.")
  unlink(pobrany)
}

slownik <- c(PL21 = "małopolskie", PL22 = "śląskie", PL41 = "wielkopolskie",
             PL42 = "zachodniopomorskie", PL43 = "lubuskie", PL51 = "dolnośląskie",
             PL52 = "opolskie", PL61 = "kujawsko-pomorskie", PL62 = "warmińsko-mazurskie",
             PL63 = "pomorskie", PL71 = "łódzkie", PL72 = "świętokrzyskie",
             PL81 = "lubelskie", PL82 = "podkarpackie", PL84 = "podlaskie",
             PL91 = "mazowieckie", PL92 = "mazowieckie")

granice <- st_read(granice_plik, quiet = TRUE) |>
  filter(CNTR_CODE == "PL", NUTS_ID %in% names(slownik)) |>
  mutate(wojewodztwo = unname(slownik[NUTS_ID])) |>
  st_transform(2180) |>
  st_make_valid() |>
  group_by(wojewodztwo) |>
  summarise(.groups = "drop")
stopifnot(nrow(granice) == 16L, all(regiony$wojewodztwo %in% granice$wojewodztwo))

grupy_mapy <- c("informatyczna", "techniczna")
polaczenie <- tidyr::expand_grid(wojewodztwo = granice$wojewodztwo,
                                grupa_kierunku = grupy_mapy) |>
  left_join(regiony, by = c("wojewodztwo", "grupa_kierunku")) |>
  mutate(
    za_malo_danych = coalesce(za_malo_danych, TRUE),
    grupa_kierunku = factor(grupa_kierunku, levels = grupy_mapy)
  )
mapa <- left_join(granice, polaczenie, by = "wojewodztwo", relationship = "one-to-many")
stopifnot(nrow(mapa) == 32L)

odchylenia_wwz <- 100 * (mapa$wwz_p1[!mapa$za_malo_danych] - 1)
limit_wwz <- krok_legendy_w4 *
  ceiling(max(c(krok_legendy_w4, abs(odchylenia_wwz)), na.rm = TRUE) / krok_legendy_w4)
etykieta_proc_w4 <- label_number(accuracy = 0.1, decimal.mark = ",", suffix = "%",
                                 style_positive = "plus", style_negative = "minus")
opis_x_w4 <- "× oznacza brak wyniku lub mniej niż 100 absolwentów w danej grupie kierunków."
zrodlo_w4 <- "Źródło danych: ELA. Granice: Eurostat GISCO, NUTS 2024. © EuroGeographics for the administrative boundaries."

mapa_wskaznika <- function(kolumna, tytul, wyjasnienie, skala) {
  dane_mapy <- mapa |>
    mutate(wartosc = if_else(za_malo_danych, NA_real_, as.numeric(.data[[kolumna]])))
  if (kolumna == "wwz_p1") {
    dane_mapy <- dane_mapy |>
      mutate(
        roznica_proc = 100 * (wartosc - 1),
        etykieta = case_when(is.na(roznica_proc) ~ "×",
                             round(roznica_proc, 1) == 0 ~ "0%",
                             TRUE ~ etykieta_proc_w4(roznica_proc)),
        kolor_tekstu = if_else(abs(roznica_proc) >= 0.75 * limit_wwz,
                              "white", "#172D43", missing = "#586579")
      )
    podpisy <- st_set_geometry(dane_mapy, st_point_on_surface(st_geometry(dane_mapy)))
    wykres <- ggplot(dane_mapy) +
      geom_sf(aes(fill = roznica_proc), colour = "#FFFFFF", linewidth = 0.35) +
      geom_sf_text(data = podpisy, aes(label = etykieta, colour = kolor_tekstu),
                   size = 3, fontface = "bold") +
      scale_colour_identity()
  } else {
    brak_wyniku <- dane_mapy |> filter(is.na(wartosc))
    st_geometry(brak_wyniku) <- st_point_on_surface(st_geometry(brak_wyniku))
    wykres <- ggplot(dane_mapy) +
      geom_sf(aes(fill = wartosc), colour = "#FFFFFF", linewidth = 0.35) +
      geom_sf_text(data = brak_wyniku, label = "×", colour = "#586579", size = 4)
  }
  wykres +
    facet_wrap(vars(grupa_kierunku), ncol = kolumny_map_w4,
               labeller = as_labeller(etykiety[grupy_mapy])) +
    coord_sf(datum = NA) +
    skala +
    labs(
      title = tytul,
      subtitle = "Pierwszy rok po dyplomie · studia II stopnia · roczniki 2014–2024",
      caption = paste(wyjasnienie, "Województwo według miejsca studiowania.",
                      opis_x_w4, zrodlo_w4, sep = "\n")
    ) +
    theme_void(base_size = 12) + motyw +
    theme(
      axis.text = element_blank(), axis.ticks = element_blank(),
      axis.title = element_blank(), panel.grid = element_blank(),
      strip.text = element_text(face = "bold", margin = margin(6, 2, 6, 2)),
      panel.spacing = grid::unit(6, "mm")
    )
}

pasek <- guide_colourbar(barwidth = grid::unit(72, "mm"))
szary <- "#DBE0E5"
w4 <- switch(wskaznik_w4,
WWZ = mapa_wskaznika(
  "wwz_p1", "Zarobki absolwentów według województwa",
  "+20% oznacza zarobki o 20% wyższe od średniej w powiecie zamieszkania absolwenta.",
  scale_fill_gradient2(
    low = kolory_wwz_w4[["ponizej"]], mid = kolory_wwz_w4[["zero"]],
    high = kolory_wwz_w4[["powyzej"]], midpoint = 0, na.value = szary,
    limits = c(-limit_wwz, limit_wwz),
    breaks = seq(-limit_wwz, limit_wwz, by = krok_legendy_w4),
    labels = label_number(accuracy = 1, suffix = "%",
                          style_positive = "plus", style_negative = "minus"),
    name = "Zarobki względem lokalnej średniej",
    guide = guide_colourbar(barwidth = grid::unit(115, "mm"),
                            theme = theme(legend.title.position = "top",
                                          legend.title = element_text(hjust = 0.5)))
  )
),
WWB = mapa_wskaznika(
  "wwb_p1", "Gdzie bezrobocie absolwentów było relatywnie niższe?",
  "WWB = 1 oznacza bezrobocie na poziomie lokalnej stopy bezrobocia. Niższa wartość oznacza korzystniejszy wynik.",
  scale_fill_gradient2(low = "#235A91", mid = "#FFF8EE", high = "#B34D17",
                       midpoint = 1, na.value = szary, labels = liczba,
                       name = "WWB", guide = pasek)
),
PLN = mapa_wskaznika(
  "zarobki_zl_p1", "Ile zarabiali absolwenci w różnych województwach?",
  "Zarobki podano w złotych z danego okresu, bez korekty o inflację.",
  scale_fill_gradient(low = "#E6EFF8", high = "#235A91", na.value = szary,
                      labels = scales::label_number(big.mark = " ", suffix = " zł"),
                      name = "Średnie zarobki nominalne", guide = pasek)
),
stop("Ustaw wskaznik_w4 na WWZ, WWB albo PLN."))

# ZAPIS -------------------------------------------------------------------
wykresy <- list(W1 = w1, W2 = w2, W3 = w3, W4 = w4, W5 = w5, W6 = w6)
nazwy <- c(
  W1 = "W1_zarobki_przez_piec_lat",
  W2 = "W2_zarobki_i_bezrobocie",
  W3 = "W3_start_w_kolejnych_rocznikach",
  W4 = "W4_mapa_wojewodztw",
  W5 = "W5_zarobki_na_uczelniach",
  W6 = "W6_doswiadczenie_przed_dyplomem"
)

dir.create(katalog_wynikow, recursive = TRUE, showWarnings = FALSE)
for (id in names(wykresy)) {
  ustaw <- uklad[uklad$wykres == id, ]
  wykresy[[id]] <- dopasuj_uklad(wykresy[[id]], id)
  if (id == "W3") {
    # Domyślny tytuł w theme_minimal ma rozmiar rel(1.2).
    wykresy[[id]] <- wykresy[[id]] + theme(plot.title = element_text(size = rel(1.2 * 1.15)))
  }
  if (!opisy_w_png) {
    podpis_mapy <- if (id == "W4") paste(opis_x_w4, zrodlo_w4, sep = "\n") else NULL
    wykresy[[id]] <- wykresy[[id]] +
      labs(subtitle = NULL, caption = podpis_mapy)
  }
  do_zapisu <- wykresy[[id]]
  if (id %in% c("W5", "W6")) {
    # Podpis osi X wyśrodkowany w tym samym obszarze co tytuł wykresu.
    do_zapisu <- ggplotGrob(do_zapisu)
    kolumny <- c("l", "r")
    do_zapisu$layout[do_zapisu$layout$name == "xlab-b", kolumny] <-
      do_zapisu$layout[do_zapisu$layout$name == "title", kolumny]
  }
  ggsave(file.path(katalog_wynikow, paste0(nazwy[[id]], ".png")),
         do_zapisu, width = ustaw$szerokosc, height = ustaw$wysokosc,
         units = "cm", dpi = 300, bg = "white")
  if (interactive() && pokaz_w_plots) {
    if (id %in% c("W5", "W6")) {
      grid::grid.newpage()
      grid::grid.draw(do_zapisu)
    } else {
      print(do_zapisu)
    }
  }
}
message("Zapisano W1–W6 w: ", normalizePath(katalog_wynikow))
