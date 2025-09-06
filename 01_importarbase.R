library(googlesheets4)


# Forzar re-autenticación con permisos de Google Sheets
gs4_auth(cache = ".secrets", scopes = "https://www.googleapis.com/auth/spreadsheets.readonly")
         
# URL de la hoja de respuestas del Form
sheet_url <- "https://docs.google.com/spreadsheets/d/18isH-DOoBI6wqILI6E9xMrb0baw6Sca6sx-uS5FqcxY/edit?usp=sharing"

# Leer datos
responses <- read_sheet(sheet_url)
