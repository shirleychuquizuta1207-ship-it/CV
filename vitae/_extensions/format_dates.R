# _extensions/format_dates.R
#
# Reconstrucción del script usado por cv-flozano.qmd / cv-victor.qmd:
#   cv <- gs %>% range_read("cv-sp") %>% format_dates(language = params$lg)
#
# Toma el data.frame leído del Google Sheet (debe tener columnas de fecha de
# inicio y fin) y agrega una columna DATES con el texto ya formateado, por
# ejemplo: "Ago 2007 – Dic 2012", "Ene 2016", "Jul 2025 – Actualidad".
#
# Si tu Google Sheet usa nombres de columna distintos a los que se buscan
# abajo (START/END), ajusta el vector `start_candidates` / `end_candidates`.

format_dates <- function(df, language = c("sp", "en")) {

  language <- match.arg(language)

  months_es <- c("Ene","Feb","Mar","Abr","May","Jun","Jul","Ago","Sep","Oct","Nov","Dic")
  months_en <- c("Jan","Feb","Mar","Apr","May","Jun","Jul","Aug","Sep","Oct","Nov","Dec")
  months    <- if (language == "sp") months_es else months_en
  present   <- if (language == "sp") "Actualidad" else "Present"

  # nombres de columna posibles para inicio/fin en el sheet
  start_candidates <- c("START", "START_DATE", "FROM", "SDATE", "INICIO")
  end_candidates   <- c("END", "END_DATE", "TO", "EDATE", "FIN")

  start_col <- start_candidates[start_candidates %in% names(df)][1]
  end_col   <- end_candidates[end_candidates %in% names(df)][1]

  if (is.na(start_col) || is.na(end_col)) {
    stop(
      "format_dates(): no encontre columnas de fecha esperadas (START/END). ",
      "Columnas disponibles en el sheet: ", paste(names(df), collapse = ", "),
      ". Edita start_candidates/end_candidates en _extensions/format_dates.R ",
      "para que coincidan con los nombres reales."
    )
  }

  fmt_one <- function(d) {
    if (is.na(d)) return(NA_character_)
    d <- as.Date(d)
    paste(months[as.integer(format(d, "%m"))], format(d, "%Y"))
  }

  start_dates <- suppressWarnings(as.Date(df[[start_col]]))
  end_dates   <- suppressWarnings(as.Date(df[[end_col]]))

  dates_txt <- mapply(function(s, e) {

    s_txt <- fmt_one(s)

    # sin fecha de fin -> en curso
    if (is.na(e)) {
      if (is.na(s_txt)) return(present)
      return(paste(s_txt, "\u2013", present))
    }

    e_txt <- fmt_one(e)

    # sin fecha de inicio -> solo se muestra la de fin
    if (is.na(s_txt)) return(e_txt)

    # mismo mes/año -> una sola fecha (ej. graduaciones, reconocimientos puntuales)
    if (identical(s_txt, e_txt)) return(s_txt)

    paste(s_txt, "\u2013", e_txt)

  }, start_dates, end_dates)

  df$DATES <- unlist(dates_txt, use.names = FALSE)
  df

}
