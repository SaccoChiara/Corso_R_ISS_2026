# ================================================================
# CREA IL FILE presentazioni_corso_R.zip CON I PDF DELLE PRESENTAZIONI
# ================================================================
#
# Viene eseguito in automatico da Quarto prima di ogni render del sito
# (vedi "pre-render" in _quarto.yml): non serve lanciarlo a mano.
#
# Nello zip mette SOLO i file .pdf della cartella Presentazioni/:
# restano fuori le demo, le correzioni, le immagini e i .pptx.
# ================================================================

origine  <- "Presentazioni"
cartella <- "presentazioni_corso_R"
file_zip <- file.path(getwd(), "presentazioni_corso_R.zip")

# 1. i PDF da includere (solo quelli nella cartella, non nelle sottocartelle)
pdf <- list.files(origine, pattern = "\\.pdf$", full.names = TRUE)

# se la cartella non c'e' (per esempio su un altro computer) non fa niente
if (length(pdf) == 0) {
  message("Nessun PDF in ", origine, ": zip delle presentazioni non creato")
} else {
  # 2. copia dei PDF in una cartella temporanea
  appoggio <- file.path(tempfile("zip_presentazioni"), cartella)
  dir.create(appoggio, recursive = TRUE, showWarnings = FALSE)
  invisible(file.copy(pdf, appoggio))
  
  # 3. creazione dello zip, con la cartella presentazioni_corso_R al suo interno
  if (file.exists(file_zip)) file.remove(file_zip)
  zip::zip(file_zip, files = cartella, root = dirname(appoggio), mode = "mirror")
  unlink(dirname(appoggio), recursive = TRUE)
  
  message("Creato presentazioni_corso_R.zip con ", length(pdf), " PDF")
}