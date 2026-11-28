### Corso base di R per la gestione e analisi dei dati
### Obiettivo: trasformazione e integrazione dei dati (Modulo 7)
### Autore: Marco Rossi
### Data di creazione: 3 dicembre 2026
### Contatto: marco.rossi@iss.it

# Questa è la versione corretta dello script join.R.
# Usala per confrontarla con il tuo script o per ripartire se qualcosa
# non funziona. Per aprire l'indice delle sezioni: Ctrl+Shift+O
# (Cmd+Shift+O su Mac).

# Caricamento pacchetti ---------------------------------------------------
pacman::p_load(
  rio,       # importazione ed esportazione dei dati
  skimr,     # panoramica dei dati
  janitor,   # pulizia dei dati e tabelle
  lubridate, # lavorare con le date
  epikit,    # classi di età
  gtsummary, # tabelle descrittive
  flextable, # tabelle da presentare
  tidyverse  # gestione e visualizzazione dei dati
)


# Importazione dati -------------------------------------------------------
dati_clean <- import("dati/dati_clean.rds")   # la coorte, una riga per persona
regioni    <- import("dati/regioni.rds")      # nome e popolazione delle regioni
richiami   <- import("dati/richiami.rds")     # dosi di richiamo, una riga per dose


# Join con le regioni -----------------------------------------------------
# left_join() tiene tutte le righe di dati_clean e aggiunge le colonne di
# regioni. La chiave ha nomi diversi nei due dataframe: region e codice_regione.
dati_regioni <- dati_clean %>%
  left_join(regioni, by = join_by(region == codice_regione))


# Richiami: una riga per persona ------------------------------------------
# richiami è in formato lungo (una riga per dose): pivot_wider() lo porta in
# formato largo, con una colonna per ogni dose
richiami_largo <- richiami %>%
  pivot_wider(names_from  = dose,
              values_from = data_dose)

# ora ogni persona ha una sola riga in entrambi i dataframe: il join è
# uno a uno, e relationship = "one-to-one" lo fa controllare a R
dati_richiami <- dati_clean %>%
  left_join(richiami_largo, by = "id_subject", relationship = "one-to-one")


# Copertura dei richiami per regione e stato HIV --------------------------
# percentuale di persone con almeno un richiamo (richiamo_1 non mancante),
# per regione e stato HIV; poi una colonna per stato HIV e il nome delle regioni
richiami_regione_hiv <- dati_richiami %>%
  group_by(region, hiv_status) %>%
  summarise(perc_richiamo = round(mean(!is.na(richiamo_1)) * 100, 1),
            .groups = "drop") %>%
  pivot_wider(names_from   = hiv_status,
              names_prefix = "hiv_",
              values_from  = perc_richiamo) %>%
  left_join(regioni, by = join_by(region == codice_regione))

# salvataggio nella cartella output: .rds per R, .xlsx per Excel
export(richiami_regione_hiv, "output/richiami_regione_hiv.rds")
export(richiami_regione_hiv, "output/richiami_regione_hiv.xlsx")


# Area di prova -----------------------------------------------------------
# Qui provi i comandi prima di aggiungerli allo script (il contenuto può variare).
