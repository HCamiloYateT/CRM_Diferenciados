# Banderas ----

.bandera_pais <- function(iso) {
  if (length(iso) != 1L || is.na(iso) || !grepl("^[A-Z]{2}$", iso)) return(NULL)
  tags$img(src = paste0(.url_banderas, "/", tolower(iso), ".svg"), alt = "",
           width = 24, height = 18, loading = "lazy")
}
