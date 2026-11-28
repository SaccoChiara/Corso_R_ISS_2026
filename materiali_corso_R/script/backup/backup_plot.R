### Corso base di R per la gestione e analisi dei dati
### Obiettivo: grafici con ggplot2 (Moduli 5, 6 e 8)
### Autore: Marco Rossi
### Data di creazione: 2 dicembre 2026
### Contatto: marco.rossi@iss.it

# Questa è la versione corretta dello script plot.R.
# Usala per confrontarla con il tuo script o per ripartire se qualcosa
# non funziona. Per aprire l'indice delle sezioni: Ctrl+Shift+O
# (Cmd+Shift+O su Mac).
#
# Ogni grafico ggplot2 si costruisce a livelli, uniti da +:
# ggplot(data, aes(...)) dice quali dati usare e quali variabili mettere
# sugli assi, i colori, ecc.; geom_...() sceglie il tipo di grafico;
# scale_...(), labs(), theme() e facet_wrap() ne curano l'aspetto.

# Caricamento pacchetti ---------------------------------------------------
pacman::p_load(
  rio,       # importazione ed esportazione dei dati
  skimr,     # panoramica dei dati
  janitor,   # pulizia dei dati e tabelle
  lubridate, # lavorare con le date
  epikit,    # classi di età
  gtsummary, # tabelle descrittive
  flextable, # tabelle da presentare
  sf,        # dati spaziali e mappe (Modulo 08)
  apyramid,  # piramidi per età e sesso (Modulo 08)
  tidyverse  # gestione e visualizzazione dei dati
)


# Importazione dati -------------------------------------------------------
dati_clean <- import("dati/dati_clean.rds")              # la coorte
regioni_sf <- read_sf("dati/shapefiles/regioni.shp")     # confini delle regioni (Modulo 08)
regioni    <- import("dati/regioni.rds")                 # popolazione delle regioni (Modulo 08)


# Modulo 05 - Data Visualization con ggplot2 (Parte 1) =====================

# Diagnosi di COVID-19 -----------------------------------------------------
# event (0/1) diventa un factor con etichette leggibili, da usare nei grafici
dati_clean <- dati_clean %>%
  mutate(covid = factor(event,
                        levels = c(0, 1),
                        labels = c("Senza diagnosi", "Con diagnosi")))

# Età per regione ----------------------------------------------------------
ggplot(
  data = dati_clean,                        # coorte di vaccinati
  mapping = aes(
    x = region,                             # regione sull'asse x
    y = age,                                # età sull'asse y
    fill = region)) +                       # riempimento per regione
  geom_boxplot() +                          # un boxplot per regione
  labs(
    title = "Età alla vaccinazione per regione",
    subtitle = "Persone con e senza HIV",
    x = "Regione",
    y = "Età (anni)",
    caption = "Grafico modulo 5",
    fill = "Regione")

# Vaccinati per regione e classe d'età -------------------------------------
# geom_bar() conta da solo le righe; position = "dodge" affianca le barre
ggplot(data = dati_clean, mapping = aes(x = region, fill = age_group)) +
  geom_bar(position = "dodge")

# Dati aggregati -----------------------------------------------------------
# se i conteggi sono già calcolati si usa geom_col(), con il valore sull'asse y
vaccinati_regione <- dati_clean %>%
  group_by(region) %>%
  summarise(n_vaccinati = n(), .groups = "drop")

ggplot(data = vaccinati_regione, mapping = aes(x = region, y = n_vaccinati)) +
  geom_col()

# Istogramma ---------------------------------------------------------------
# vaccinati nel tempo: una barra ogni 7 giorni, etichette mensili in italiano
ggplot(data = dati_clean, mapping = aes(x = date_vacc)) +
  geom_histogram(binwidth = 7, fill = "darkgreen") +
  scale_x_date(
    date_breaks = "1 month",
    labels = scales::label_date("%b %Y", locale = "it"))

# Riquadri facet -----------------------------------------------------------
# lo stesso istogramma in due riquadri, uno per stato HIV
ggplot(data = dati_clean, mapping = aes(x = date_vacc)) +
  geom_histogram(binwidth = 7) +
  facet_wrap(~ hiv)

# Salvare il grafico -------------------------------------------------------
# persone con HIV della regione A
ant_cd4_A <- dati_clean %>%
  filter(region == 'A' & hiv == 'Con HIV')

# il grafico salvato in un oggetto non viene mostrato: per vederlo si
# scrive il suo nome
scatter_anticorpi <- ggplot(data = ant_cd4_A, mapping = aes(x = cd4, y = anticorpi, color = covid)) +
  geom_point(alpha = 0.1) +
  geom_smooth() +
  labs(
    title = "Livello di anticorpi per età",
    x = "CD4",
    y = "Livello di anticorpi",
    color = "COVID-19")

scatter_anticorpi

# salvataggio in PNG nella cartella output (larghezza e altezza in pollici)
ggsave(
  plot = scatter_anticorpi,
  filename = "output/scatter_anticorpi.png",
  width = 10,
  height = 6,
  dpi = 300)


# Modulo 06 - Data Visualization con ggplot2 (Parte 2) =====================

# Colori scelti a mano -----------------------------------------------------
# scale_fill_manual() decide colori, ordine e testo della legenda;
# aesthetics = c("fill", "color") applica la stessa scala a barre e punti
ggplot(data = dati_clean, mapping = aes(x = region, fill = hiv, color = hiv)) +
  geom_bar(alpha = 0.5) +
  geom_point(stat = "count", position = "stack", size = 3) +
  scale_fill_manual(
    name = "Stato HIV",                             # titolo della legenda
    values = c(                                     # colori
      "Senza HIV" = "#2a9d8f",
      "Con HIV"   = "#e76f51"),
    breaks = c("Con HIV", "Senza HIV"),             # livelli e ordine in legenda
    labels = c(                                     # testo in legenda
      "Con HIV"   = "Persone con HIV",
      "Senza HIV" = "Controlli"),
    aesthetics = c("fill", "color"))                # estetiche coinvolte

# Palette predefinite ------------------------------------------------------
# viridis: una palette già pronta, leggibile anche da chi non distingue i colori
ggplot(data = dati_clean, mapping = aes(x = region, fill = chrls_index)) +
  geom_bar() +
  scale_fill_viridis_d()

# Vaccinati per giorno -----------------------------------------------------
# numero di vaccinati ed età media per ogni giorno della campagna
vaccinati_giorno <- dati_clean %>%
  group_by(date_vacc) %>%
  summarise(n_vaccinati = n(),
            eta_media = mean(age, na.rm = TRUE),
            .groups = "drop")

# colore continuo: dal giallo chiaro (più giovani) al rosso scuro (più anziani)
ggplot(data = vaccinati_giorno, mapping = aes(x = date_vacc, y = n_vaccinati, color = eta_media)) +
  geom_point() +
  scale_color_gradient(
    low = "lightyellow",
    high = "darkred") +
  scale_x_date(
    date_breaks = "1 month",
    labels = scales::label_date("%b\n%Y", locale = "it")) +
  labs(
    title = "Vaccinati per giorno nel corso della campagna vaccinale",
    x = "Data di vaccinazione",
    y = "Numero di vaccinati",
    color = "Età media (anni)")

# Percentuali --------------------------------------------------------------
# position = "fill": ogni barra arriva al 100%; la didascalia si aggiorna da sola
ggplot(data = dati_clean, mapping = aes(x = region, fill = age_group)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::label_percent()) +
  labs(
    caption =
      paste0("n = ", nrow(dati_clean), " vaccinati", "\n",
             sum(dati_clean$hiv == "Con HIV", na.rm = TRUE), " persone con HIV", "\n",
             "Grafico prodotto il ", Sys.Date()))

# Modificare il tema -------------------------------------------------------
# prima il tema completo (theme_minimal), poi le modifiche con theme()
ggplot(data = dati_clean, mapping = aes(x = region, fill = age_group)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::label_percent()) +
  theme_minimal() +
  theme(
    legend.position = "bottom",                     # legenda in basso
    axis.title = element_text(face = "bold"),       # nomi assi in grassetto
    panel.grid.minor = element_blank())             # niente griglia secondaria


# Modulo 08 - Altri grafici ================================================

# Epicurva ----------------------------------------------------------------
# tutti i lunedì, dalla settimana della prima vaccinazione a quella dopo l'ultima
settimane <- seq.Date(
  from = floor_date(min(dati_clean$date_vacc), unit = "week", week_start = 1),
  to   = ceiling_date(max(dati_clean$date_vacc), unit = "week", week_start = 1),
  by   = "week")

# curva settimanale: settimane da lunedì a domenica
ggplot(data = dati_clean, mapping = aes(x = date_vacc)) +
  geom_histogram(breaks = settimane, closed = "left") +
  scale_x_date(
    date_breaks = "1 month",
    labels = scales::label_date("%b\n%Y", locale = "it")) +
  labs(x = "Settimana di vaccinazione", y = "Vaccinati")

# vaccinati per settimana, comprese le settimane senza vaccinati
vacc_settimana <- dati_clean %>%
  mutate(settimana = floor_date(date_vacc, unit = "week", week_start = 1)) %>%
  count(settimana) %>%
  complete(settimana = seq.Date(from = min(settimana), to = max(settimana), by = "week"),
           fill = list(n = 0))

# curva settimanale con i numeri di settimana ISO
ggplot(data = vacc_settimana, mapping = aes(x = settimana, y = n)) +
  geom_col(width = 5) +
  scale_x_date(
    breaks = seq.Date(from = min(settimane), to = max(settimane), by = "4 weeks"),
    labels = scales::label_date("%G-W%V")) +
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5)) +
  labs(x = "Settimana di vaccinazione", y = "Vaccinati")


# Heatmap -----------------------------------------------------------------
# quota con Charlson 3+ per classe d'età e stato HIV
charlson_eta <- dati_clean %>%
  filter(!is.na(age_cat)) %>%
  group_by(age_cat, hiv) %>%
  summarise(
    n = n(),
    quota_ch3 = mean(chrls_index %in% c("3-4", "5+")),
    .groups = "drop")

# una casella colorata per combinazione, con la percentuale e il numero di persone
ggplot(data = charlson_eta, mapping = aes(x = hiv, y = age_cat, fill = quota_ch3)) +
  geom_tile() +
  geom_text(mapping = aes(label = paste0(scales::percent(quota_ch3, accuracy = 1),
                                         "\n(n = ", n, ")"))) +
  scale_fill_distiller(palette = "YlOrRd", direction = 1,
                       labels = scales::label_percent()) +
  labs(x = NULL, y = "Classe d'età", fill = "Charlson 3+")


# Mappe -------------------------------------------------------------------
# tasso di vaccinati per regione
vacc_regione <- dati_clean %>%
  count(region, name = "n_vaccinati")

# primo join: la popolazione
tassi_regione <- vacc_regione %>%
  left_join(regioni, by = join_by(region == codice_regione)) %>%
  mutate(tasso = n_vaccinati / popolazione * 100000)

# secondo join: la geometria (si parte da regioni_sf, così resta un oggetto sf)
mappa_vacc <- regioni_sf %>%
  left_join(tassi_regione, by = "region")

ggplot(data = mappa_vacc) +
  geom_sf(mapping = aes(fill = tasso)) +
  geom_sf_text(mapping = aes(label = region)) +
  scale_fill_distiller(palette = "YlOrRd", direction = 1) +
  theme_void() +
  labs(title = "Vaccinati della coorte per regione",
       fill = "Vaccinati per\n100.000 abitanti")

# proporzione di persone con HIV per regione
proporzione_hiv <- dati_clean %>%
  group_by(region) %>%
  summarise(proporzione_hiv = mean(hiv == "Con HIV"), .groups = "drop")

mappa_prop_hiv <- regioni_sf %>%
  left_join(proporzione_hiv, by = "region")

ggplot(data = mappa_prop_hiv) +
  geom_sf(mapping = aes(fill = proporzione_hiv)) +
  geom_sf_text(mapping = aes(label = scales::percent(proporzione_hiv, accuracy = 1))) +
  scale_fill_distiller(palette = "YlOrRd", direction = 1,
                       labels = scales::label_percent()) +
  theme_void() +
  labs(fill = "Proporzione\ncon HIV")


# Piramidi ----------------------------------------------------------------
# sesso come factor: i maschi sempre a sinistra
dati_clean <- dati_clean %>%
  mutate(sex = factor(sex, levels = c("M", "F")))

# una piramide per le persone con HIV e una per quelle senza
age_pyramid(data = filter(dati_clean, hiv == "Con HIV"),
            age_group = "age_cat", split_by = "sex",
            proportional = TRUE)

age_pyramid(data = filter(dati_clean, hiv == "Senza HIV"),
            age_group = "age_cat", split_by = "sex",
            proportional = TRUE)

# conteggi per classe d'età e sesso, per la piramide da dati aggregati
piramide_agg <- dati_clean %>%
  filter(!is.na(age_cat), !is.na(sex)) %>%
  count(age_cat, sex)

# piramide personalizzata: age_pyramid() crea un grafico ggplot2,
# quindi si possono aggiungere livelli con +
age_pyramid(data = dati_clean, age_group = "age_cat", split_by = "sex",
            proportional = TRUE) +
  theme_minimal() +
  scale_fill_manual(values = c("F" = "#2a9d8f", "M" = "#e76f51")) +
  labs(x = "Classe d'età", y = "Proporzione", fill = "Sesso")


# Area di prova -----------------------------------------------------------
# Qui provi i comandi prima di aggiungerli allo script (il contenuto può variare).
