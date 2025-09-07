# =======================
# DEPENDENCIAS
# =======================
library(googlesheets4)
library(dplyr)
library(tidyr)
library(stringr)
library(rlang)
library(tidytext)           # (todavía no lo usamos, pero queda listo)
library(quanteda)           # (lo usaremos después)
library(ggplot2); 
library(ggwordcloud)  # para nubes más tarde
library(quanteda.textplots)
library(quanteda.textstats)


# =======================
# AUTENTICACIÓN + LECTURA
# =======================
gs4_auth(cache = ".secrets", scopes = "https://www.googleapis.com/auth/spreadsheets.readonly")
sheet_url <- "https://docs.google.com/spreadsheets/d/18isH-DOoBI6wqILI6E9xMrb0baw6Sca6sx-uS5FqcxY/edit?usp=sharing"
responses <- read_sheet(sheet_url)

# =======================
# RENOMBRE DE COLUMNAS
# =======================
responses <- responses %>%
  rename(
    timestamp      = `Marca temporal`,
    equipo         = `Equipo de Trabajo`,
    nota_dir       = `¿Qué nota le ponen al desempeño del Directorio?  \n(por ejemplo: capacidad de organización, cumplimiento de acuerdos, claridad en la conducción, respuesta oportuna frente a problemas)`,
    nota_dir_apoyo = `¿Qué nota le ponen a la colaboración entregada a su Grupo de Trabajo por parte del Directorio?\n(por ejemplo: apoyo en gestión, acompañamiento en tareas, orientación clara, disposición para resolver dificultades del grupo)`,
    positivo_dir   = `¿Qué aspectos positivos destacas del trabajo del actual Directorio?\n(por ejemplo: cercanía con los socios, apoyo a iniciativas de base, capacidad de resolver urgencias, comunicación transparente)`,
    mejora_dir     = `¿Qué aspectos creen que se podrían mejorar (crítica constructiva) en el funcionamiento del actual Directorio? \n(por ejemplo: mayor regularidad en la comunicación, mejor distribución de responsabilidades, más apoyo metodológico a los grupos, seguimiento más claro de acuerdos)`,
    nota_grupo     = `¿Qué nota le ponen al desempeño del Grupo de Trabajo?\n\nEjemplo:\n\n1) El equipo ni siquiera está constituido o no trabaja)\n\n2) Existe nominalmente, pero casi no se reúne ni cumple tareas)\n\n3) Existe de facto, pero se reune con poca frecuencia y realiza pocas tareas)\n\n4) Tiene calendario y roles, cumple tareas y acuerdos regularmente)\n\n5) Tiene roles claros, reuniones periódicas, es capaz de planificar, operacionalizar en tareas la planificación y cumplirlas)`,
    nota_grupo_col = `¿Qué nota le ponen a la colaboración interna dentro de su Grupo de Trabajo?\n\nEjemplo:\n\n1) El grupo no funciona o el clima es pésimo: no hay reuniones, no se cumplen tareas o el trato es conflictivo y desmotivante).\n\n2) El grupo cumple lo mínimo o el clima es tenso: hay reuniones aisladas pero sin resultados claros o las interacciones son poco respetuosas).\n\n3) El grupo se organiza de forma parcial o el clima es intermitente: se cumplen algunas tareas pero otras se atrasan o el ambiente es a veces cordial y otras indiferente).\n\n4) El grupo cumple la mayoría de sus tareas o el clima es positivo: se hacen reuniones periodicas con resultados utiles o hay respeto y apoyo mutuo aunque falten algunos ajustes).\n\n5) El grupo funciona con eficiencia y el clima es excelente: tareas y reuniones al día o ambiente de confianza y compañerismo que motiva a colaborar).`,
    positivo_grupo = `¿Qué aspectos positivos destacan del trabajo realizado por su Grupo?  (por ejemplo: cumplimiento de tareas a tiempo, buena organización, apoyo mutuo, ambiente respetuoso, participación activa)`,
    mejora_grupo   = `¿Qué aspectos creen que se podrían mejorar (crítica constructiva) en el funcionamiento de su Grupo de Trabajo?  (por ejemplo: mayor frecuencia de reuniones, mejor comunicación interna, distribución más clara de roles, seguimiento de acuerdos, resolución de conflictos)`,
    solucion_dir   = `¿Qué soluciones proponen respecto a los aspectos a mejorar por el Directorio?`,
    solucion_grupo = `¿Qué soluciones proponen respecto a los aspectos a mejorar por su Grupo de Trabajo?`,
    nombre         = `Nombre Socia/o`,
    opinion_club   = `¿Cuál es tu opinión respecto al funcionamiento del club (por ejemplo: ambiente general, nivel de organización, participación de socias/os, actividades que se realizan)`,
    mejora_club    = `¿Qué crees que debería mejorar en el actual funcionamiento del club?\n(por ejemplo: comunicación con la asamblea, transparencia en decisiones, diversidad de actividades)`
  )

# =======================
# VALIDACIÓN BÁSICA
# =======================
responses <- responses %>%
  filter(!is.na(nombre), !is.na(timestamp)) %>%
  group_by(nombre) %>%
  slice_max(order_by = timestamp, n = 1, with_ties = FALSE) %>%
  ungroup()

# =======================
# FUNCIONES DE TEXTO
# =======================
# 1) quitar tildes en vocales, conservando ñ/Ñ
strip_accents_keep_enye <- function(x) {
  x <- gsub("[áàäâ]", "a", x, perl = TRUE)
  x <- gsub("[éèëê]", "e", x, perl = TRUE)
  x <- gsub("[íìïî]", "i", x, perl = TRUE)
  x <- gsub("[óòöô]", "o", x, perl = TRUE)
  x <- gsub("[úùüû]", "u", x, perl = TRUE)
  x <- gsub("[ÁÀÄÂ]", "a", x, perl = TRUE)
  x <- gsub("[ÉÈËÊ]", "e", x, perl = TRUE)
  x <- gsub("[ÍÌÏÎ]", "i", x, perl = TRUE)
  x <- gsub("[ÓÒÖÔ]", "o", x, perl = TRUE)
  x <- gsub("[ÚÙÜÛ]", "u", x, perl = TRUE)
  x
}

# 2) normalización inclusiva → femenino
normalize_inclusive_fem <- function(x) {
  x <- gsub("\\bl[@x]s\\b",   "las",     x, ignore.case = TRUE)  # lxs, l@s → las
  x <- gsub("\\bsoci[@x]s\\b","socias",  x, ignore.case = TRUE)  # soci@s, socixs → socias
  x <- gsub("\\bsocies\\b",   "socias",  x, ignore.case = TRUE)
  x <- gsub("\\btod[@x]s\\b", "todas",   x, ignore.case = TRUE)
  x <- gsub("\\bcompañer[@x]s\\b","compañeras", x, ignore.case = TRUE)
  x <- gsub("\\bamig[@x]s\\b","amigas",  x, ignore.case = TRUE)
  x <- gsub("\\bniñ[@x]s\\b", "niñas",   x, ignore.case = TRUE)
  x <- gsub("\\btodes\\b",    "todas",   x, ignore.case = TRUE)
  x <- gsub("\\bcompañeres\\b","compañeras", x, ignore.case = TRUE)
  x <- gsub("\\bsocies\\b",   "socias",  x, ignore.case = TRUE)
  x <- gsub("\\bl@s\\b",      "las",     x, ignore.case = TRUE)
  x
}

# 3) reemplazo de placeholders (Ariel/Tomás y “respuesta del/de grupo” → Ariel)
replace_placeholders <- function(df, col, nombre_col = "nombre") {
  ariel_name <- "Ariel De la Maza"
  tomas_name <- "Tomás Aravena Alarcón"
  
  text_raw <- as.character(df[[col]])
  lc       <- tolower(str_squish(text_raw))
  det      <- strip_accents_keep_enye(lc)
  
  pat_ariel <- regex(
    "^(?:respuesta(?:\\s+de)?\\s+ariel|ver\\s+(?:respuesta|pregunta)(?:\\s+de)?\\s+ariel|ariel\\s+respon\\w+|respon\\w+\\s+ariel)$",
    ignore_case = TRUE
  )
  pat_tomas <- regex(
    "^(?:respuesta(?:\\s+de)?\\s+tomas(?:\\s+aravena)?|ver\\s+(?:respuesta|pregunta)(?:\\s+de)?\\s+tomas(?:\\s+aravena)?|tomas(?:\\s+aravena)?\\s+respon\\w+|respon\\w+\\s+tomas(?:\\s+aravena)?)$",
    ignore_case = TRUE
  )
  pat_grupo <- regex(
    "^(?:respuesta(?:\\s+(?:del|de))?\\s+grupo|ver\\s+respuesta(?:\\s+(?:del|de))?\\s+grupo)$",
    ignore_case = TRUE
  )
  
  get_best_valid <- function(vec){
    xl <- tolower(str_squish(as.character(vec)))
    xd <- strip_accents_keep_enye(xl)
    keep <- !(str_detect(xl, pat_ariel) | str_detect(xl, pat_tomas) | str_detect(xl, pat_grupo) |
                str_detect(xd, pat_ariel) | str_detect(xd, pat_tomas) | str_detect(xd, pat_grupo))
    y <- xl[keep & !is.na(xl) & xl != ""]
    if (!length(y)) return(NA_character_)
    y[which.max(nchar(y))]
  }
  
  # respuestas canónicas buscadas por nombre en el df, para ESTA columna
  ans_ariel <- {
    v <- df[[col]][df[[nombre_col]] == ariel_name]
    get_best_valid(v)
  }
  ans_tomas <- {
    v <- df[[col]][df[[nombre_col]] == tomas_name]
    get_best_valid(v)
  }
  
  ariel_mask <- str_detect(det, pat_ariel)
  tomas_mask <- str_detect(det, pat_tomas)
  grupo_mask <- str_detect(det, pat_grupo)
  
  out <- text_raw
  if (!is.na(ans_ariel)) out[ariel_mask] <- ans_ariel
  if (!is.na(ans_tomas)) out[tomas_mask] <- ans_tomas
  if (!is.na(ans_ariel)) out[grupo_mask] <- ans_ariel  # “grupo” → Ariel
  
  out
}

# 4) PREP columna (reemplazo + limpieza + inclusivo→fem + sin tildes)
prep_eval_column <- function(df, col, normalize_inclusive = TRUE) {
  x <- replace_placeholders(df, col)
  
  # limpieza general homogénea
  x <- enc2utf8(x)
  x <- str_replace_all(x, "(https?://|www\\.)\\S+", " ")
  x <- str_replace_all(x, "[[:alnum:]._%+-]+@[[:alnum:].-]+\\.[[:alpha:].]{2,}", " ")
  x <- str_replace_all(x, "@\\S+", " ")
  x <- str_replace_all(x, "#\\S+", " ")
  x <- str_replace_all(x, "[_\\-]+", " ")
  x <- str_replace_all(x, "[^\\p{L}\\p{N}\\s]", " ")
  x <- tolower(x)
  x <- str_squish(x)
  
  if (normalize_inclusive) x <- normalize_inclusive_fem(x)
  
  x <- strip_accents_keep_enye(x)  # unifica educación/educacion etc., conserva ñ
  x
}

# =======================
# EVAL CUANTITATIVA (igual que tenías)
# =======================
resumen_dir <- responses %>%
  mutate(
    nota_dir       = as.numeric(nota_dir),
    nota_dir_apoyo = as.numeric(nota_dir_apoyo)
  ) %>%
  filter(between(nota_dir, 1, 5), between(nota_dir_apoyo, 1, 5)) %>%
  summarise(
    media_dir       = mean(nota_dir, na.rm = TRUE),
    sd_dir          = sd(nota_dir, na.rm = TRUE),
    media_dir_apoyo = mean(nota_dir_apoyo, na.rm = TRUE),
    sd_dir_apoyo    = sd(nota_dir_apoyo, na.rm = TRUE),
    n               = n()
  )

# =======================
# GENERAR socio_id + diccionario
# =======================
nombre_key <- function(x) {
  x <- as.character(x)
  x <- ifelse(is.na(x) | x == "", paste0("NA_", seq_along(x)), x)
  x <- tolower(str_squish(x))
  x <- strip_accents_keep_enye(x)
  x
}

responses <- responses %>%
  mutate(nombre_key = nombre_key(nombre))

lvl <- unique(responses$nombre_key)
responses <- responses %>%
  mutate(socio_id = as.integer(factor(nombre_key, levels = lvl)))

socio_dict <- responses %>%
  distinct(socio_id, nombre_key, nombre, equipo) %>%
  arrange(socio_id)

# =======================
# LIMPIEZA EN SITIO de las 6 columnas de texto
# =======================
text_cols <- c("positivo_dir","mejora_dir","positivo_grupo","mejora_grupo","opinion_club","mejora_club")
for (cl in text_cols) {
  responses[[cl]] <- prep_eval_column(responses, cl, normalize_inclusive = TRUE)
}

# =======================
# VISTA LARGA para análisis (doc = socio × pregunta)
# =======================
responses_long <- responses %>%
  select(socio_id, nombre, equipo, timestamp, all_of(text_cols)) %>%
  pivot_longer(
    cols      = all_of(text_cols),
    names_to  = "pregunta",
    values_to = "texto"
  ) %>%
  filter(!is.na(texto), texto != "") %>%
  mutate(
    dominio = case_when(
      str_detect(pregunta, "dir")   ~ "dir",
      str_detect(pregunta, "grupo") ~ "grupo",
      str_detect(pregunta, "club")  ~ "club",
      TRUE ~ "otro"
    ),
    sentido = if_else(str_detect(pregunta, "mejora"), "mejora", "positivo"),
    doc_id  = paste(socio_id, pregunta, sep = "::")
  ) %>%
  arrange(socio_id, pregunta)


# =======================
# nubes de palabras 
# =======================


corp <- corpus(
  responses_long,
  text_field = "texto",
  docid_field = "doc_id"
)

# --- 2) tokenize once (minimal, sensible preprocessing)
toks <- tokens(
  corp,
  remove_punct = TRUE, remove_symbols = TRUE,
  remove_numbers = TRUE, remove_separators = TRUE,
  split_hyphens = TRUE
)
toks <- tokens_tolower(toks)
toks <- tokens_remove(toks, stopwords("es"))
# optional: bigrams; set to 1 if you want unigrams only
toks <- tokens_ngrams(toks, n = 1:2)

# --- 3) dfm at doc level (docvars carried along)
dfm_all <- dfm(toks)

# optional light trim to drop ultra-rare noise (tune or omit)
dfm_all <- dfm_trim(dfm_all, min_termfreq = 2)

# save only what you need (keep it lean)
dir.create("data", showWarnings = FALSE)
saveRDS(dfm_all, file = "data/dfm_all.rds")
saveRDS(list(
  preguntas = sort(unique(docvars(dfm_all, "pregunta"))),
  equipos   = sort(unique(docvars(dfm_all, "equipo")))
), file = "data/meta.rds")