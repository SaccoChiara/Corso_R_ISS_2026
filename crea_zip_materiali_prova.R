# ================================================================
# CREA IL FILE materiali_prova.zip PER LA PROVA FINALE
# ================================================================
#
# Viene eseguito in automatico da Quarto prima di ogni render del sito
# (vedi "pre-render" in _quarto.yml): non serve lanciarlo a mano.
#
# Nello zip mette solo quello che serve agli studenti:
#   - report_tiramisu.docx   il report da ricreare
#   - dati/                  i due file di dati
#   - script/                vuota
#   - output/                vuota
# e lascia fuori i file di lavoro di RStudio (.Rproj.user, .Rhistory,
# .Rproj) e quello che c'e' in output/, cosi' gli studenti partono da
# una cartella pulita.
# ================================================================

cartella <- "materiali_prova"
file_zip <- file.path(getwd(), "materiali_prova.zip")

# 1. copia dei file da includere in una cartella temporanea
appoggio <- file.path(tempfile("zip_prova"), cartella)
dir.create(file.path(appoggio, "dati"), recursive = TRUE, showWarnings = FALSE)
file.copy(list.files(file.path(cartella, "dati"), full.names = TRUE),
          file.path(appoggio, "dati"), recursive = TRUE)
# il report da ricreare, nella cartella principale
file.copy(file.path(cartella, "report_tiramisu.docx"), appoggio)
dir.create(file.path(appoggio, "output"), showWarnings = FALSE)
dir.create(file.path(appoggio, "script"), showWarnings = FALSE)

# 2. creazione dello zip, con la cartella materiali_prova al suo interno
if (file.exists(file_zip)) file.remove(file_zip)
zip::zip(file_zip, files = cartella, root = dirname(appoggio), mode = "mirror")
unlink(dirname(appoggio), recursive = TRUE)

message("Creato materiali_prova.zip")
