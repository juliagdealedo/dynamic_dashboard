
library(httr2)
library(readr)

ZENODO_API <- "https://zenodo.org/api"

MAX_DOWNLOAD <- 500 * 1024^2
MAX_CSV <- 100 * 1024^2


# --------------------------------------------------
# 1. Configuración de la API pública
# --------------------------------------------------

zenodo_request <- function(url) {
  
  request(url) |>
    req_user_agent("ShinyZenodoDashboard/1.0") |>
    req_timeout(300) |>
    req_retry(max_tries = 3)
}


# --------------------------------------------------
# 2. Extraer ID desde DOI, URL o ID numérico
# --------------------------------------------------

zenodo_extract_id <- function(input) {
  
  input <- trimws(input)
  
  input <- sub("[?#].*$", "", input)
  input <- sub("/+$", "", input)
  
  # URL del DOI
  input <- sub(
    "^https?://(dx\\.)?doi\\.org/",
    "",
    input,
    ignore.case = TRUE
  )
  
  # DOI
  input <- sub(
    "^10\\.5281/zenodo\\.",
    "",
    input,
    ignore.case = TRUE
  )
  
  # URL de Zenodo
  input <- sub(
    "^https?://(www\\.)?zenodo\\.org/(api/)?records?/",
    "",
    input,
    ignore.case = TRUE
  )
  
  if (!grepl("^[0-9]+$", input)) {
    stop("Introduce un DOI, URL o ID válido de Zenodo.")
  }
  
  input
}


# --------------------------------------------------
# 3. Obtener los metadatos del registro
# --------------------------------------------------

zenodo_get_record <- function(input) {
  
  id <- zenodo_extract_id(input)
  
  url <- paste0(
    ZENODO_API,
    "/records/",
    id
  )
  
  zenodo_request(url) |>
    req_perform() |>
    resp_body_json()
}


# --------------------------------------------------
# 4. Listar los archivos CSV y ZIP
# --------------------------------------------------

zenodo_list_files <- function(record) {
  
  files <- record$files
  
  # Consultar el endpoint de ficheros si es necesario
  if (is.null(files) ||
      (is.null(files$entries) &&
       (!is.null(files$enabled) ||
        !is.null(files$count)))) {
    
    files <- zenodo_request(
      paste0(
        ZENODO_API,
        "/records/",
        record$id,
        "/files"
      )
    ) |>
      req_perform() |>
      resp_body_json()
  }
  
  # Compatibilidad con InvenioRDM
  if (!is.null(files$entries)) {
    files <- unname(files$entries)
  }
  
  Filter(
    function(f) {
      is.list(f) &&
        !is.null(f$key) &&
        grepl(
          "\\.(csv|zip)$",
          f$key,
          ignore.case = TRUE
        )
    },
    files
  )
}


# --------------------------------------------------
# 5. Descargar un archivo de Zenodo
# --------------------------------------------------

zenodo_download_file <- function(record_id, file) {
  
  # Comprobar tamaño
  if (!is.null(file$size) &&
      file$size > MAX_DOWNLOAD) {
    
    stop("El archivo supera el límite de descarga de 500 MB.")
  }
  
  # URL de descarga
  url <- file$links$content
  
  if (is.null(url)) {
    
    url <- paste0(
      ZENODO_API,
      "/records/",
      zenodo_extract_id(as.character(record_id)),
      "/files/",
      URLencode(
        file$key,
        reserved = TRUE,
        repeated = TRUE
      ),
      "/content"
    )
  }
  
  # Crear archivo temporal
  extension <- tools::file_ext(file$key)
  
  tmp <- tempfile(
    fileext = paste0(".", extension)
  )
  
  success <- FALSE
  
  on.exit({
    if (!success) unlink(tmp)
  }, add = TRUE)
  
  # Descargar
  zenodo_request(url) |>
    req_perform(path = tmp)
  
  # Comprobar tamaño descargado
  if (file.info(tmp)$size > MAX_DOWNLOAD) {
    stop("El archivo descargado supera el límite de 500 MB.")
  }
  
  # Verificar integridad mediante MD5
  if (!is.null(file$checksum) &&
      startsWith(file$checksum, "md5:")) {
    
    expected <- sub(
      "^md5:",
      "",
      file$checksum
    )
    
    actual <- unname(
      tools::md5sum(tmp)
    )
    
    if (!identical(
      tolower(expected),
      tolower(actual)
    )) {
      
      stop("Error de integridad del archivo (MD5).")
    }
  }
  
  success <- TRUE
  
  tmp
}


# --------------------------------------------------
# 6. Localizar los CSV dentro de data/
# --------------------------------------------------

zenodo_list_zip_csv <- function(zip_path) {
  
  # Inspeccionar ZIP sin descomprimirlo
  contents <- unzip(
    zip_path,
    list = TRUE
  )
  
  # Identificar archivos CSV
  is_csv <- grepl(
    "\\.csv$",
    contents$Name,
    ignore.case = TRUE
  )
  
  # Identificar carpeta data/ y sus subcarpetas
  in_data <- grepl(
    "(^|/)data/",
    contents$Name,
    ignore.case = TRUE
  )
  
  contents[
    is_csv & in_data,
    ,
    drop = FALSE
  ]
}


# --------------------------------------------------
# 7. Leer un CSV contenido en un ZIP
# --------------------------------------------------

zenodo_read_zip_csv <- function(zip_path, csv_path) {
  
  contents <- zenodo_list_zip_csv(zip_path)
  
  selected <- contents[
    contents$Name == csv_path,
    ,
    drop = FALSE
  ]
  
  if (nrow(selected) != 1L) {
    
    stop("No se encuentra un CSV único con esa ruta en data/.")
  }
  
  # Comprobar tamaño descomprimido
  if (selected$Length > MAX_CSV) {
    
    stop("El CSV descomprimido supera el límite de 100 MB.")
  }
  
  # Abrir conexión directamente al CSV del ZIP
  con <- unz(
    zip_path,
    filename = csv_path,
    open = "rb"
  )
  
  on.exit(
    try(close(con), silent = TRUE),
    add = TRUE
  )
  
  # Leer datos
  read_csv(
    con,
    show_col_types = FALSE,
    lazy = FALSE
  )
}


# --------------------------------------------------
# 8. Leer un CSV descargado directamente
# --------------------------------------------------

zenodo_read_csv <- function(path) {
  
  if (file.info(path)$size > MAX_CSV) {
    
    stop("El CSV supera el límite de 100 MB.")
  }
  
  read_csv(
    path,
    show_col_types = FALSE,
    lazy = FALSE
  )
}
