leer_matriz_gris <- function(ruta) {
  imagen <- png::readPNG(ruta)
  if (!is.matrix(imagen)) {
    stop("Se esperaba un PNG de un solo canal en ", ruta, call. = FALSE)
  }

  # Las filas son la coordenada vertical y las columnas la horizontal.
  round(imagen * 255)
}

cuantizar_luminancia <- function(matriz) {
  if (!is.matrix(matriz) || !is.numeric(matriz) || is.complex(matriz) ||
      !all(is.finite(matriz))) {
    stop("La imagen debe ser una matriz real de píxeles finitos.", call. = FALSE)
  }

  pmin(pmax(round(matriz), 0), 255)
}

guardar_matriz_gris <- function(matriz, ruta) {
  # La inversa puede dar decimales. Se redondean solo al exportar.
  pixeles <- cuantizar_luminancia(matriz)
  png::writePNG(pixeles / 255, target = ruta)
  invisible(ruta)
}

ruta_crominancia <- function(ruta_png) {
  paste0(tools::file_path_sans_ext(ruta_png), ".chroma.rds")
}

reconstruir_color <- function(matriz_y, archivo_crominancia, ruta_salida = NULL) {
  y <- cuantizar_luminancia(matriz_y)
  crominancia <- readRDS(archivo_crominancia)
  cb <- crominancia$cb
  cr <- crominancia$cr
  if (!identical(dim(cb), dim(y)) || !identical(dim(cr), dim(y))) {
    stop("La luminancia y la crominancia deben tener el mismo tamaño.", call. = FALSE)
  }

  verde <- y - (cb + cr) %/% 4L
  rojo <- verde + cr
  azul <- verde + cb
  rgb <- array(c(rojo, verde, azul), dim = c(dim(y), 3L))

  # Una luminancia marcada puede llevar algún canal RGB fuera del rango.
  if (!is.null(ruta_salida)) {
    png::writePNG(pmin(pmax(rgb, 0), 255) / 255, target = ruta_salida)
  }
  invisible(rgb)
}

normalizar_imagen <- function(ruta_raw, ruta_normalizada) {
  imagen <- magick::image_read(ruta_raw)[1]
  imagen <- magick::image_repage(magick::image_orient(imagen))
  dimensiones <- magick::image_info(imagen)
  if (dimensiones$matte) {
    imagen <- magick::image_background(imagen, color = "white", flatten = TRUE)
  }
  imagen <- magick::image_convert(imagen, colorspace = "sRGB")

  # Coordenadas del recorte en la imagen con la orientación corregida.
  lado <- min(dimensiones$width, dimensiones$height)
  x <- (dimensiones$width - lado) %/% 2L
  y <- (dimensiones$height - lado) %/% 2L

  cuadrada <- magick::image_crop(
    imagen,
    geometry = sprintf("%dx%d+%d+%d", lado, lado, x, y),
    gravity = "northwest"
  )
  normalizada <- magick::image_resize(
    cuadrada,
    geometry = "512x512",
    filter = "Lanczos"
  )

  # El array de bytes tiene dimensiones de canal, ancho y alto.
  canales <- unclass(magick::image_data(normalizada, channels = "rgb"))
  if (!identical(dim(canales), c(3L, 512L, 512L))) {
    stop("La imagen normalizada no tiene 512 × 512 píxeles.", call. = FALSE)
  }
  leer_canal <- function(indice) {
    t(matrix(as.integer(canales[indice, , ]), nrow = dim(canales)[2L]))
  }
  rojo <- leer_canal(1L)
  verde <- leer_canal(2L)
  azul <- leer_canal(3L)

  # El uso de división entera permite invertir la separación sin error.
  y_gris <- (rojo + 2L * verde + azul) %/% 4L
  crominancia <- list(cb = azul - verde, cr = rojo - verde)
  archivo_crominancia <- ruta_crominancia(ruta_normalizada)

  carpeta <- dirname(ruta_normalizada)
  dir.create(carpeta, recursive = TRUE, showWarnings = FALSE)
  png_temporal <- tempfile(".normalized-", tmpdir = carpeta, fileext = ".png")
  rds_temporal <- tempfile(".chroma-", tmpdir = carpeta, fileext = ".rds")
  on.exit(unlink(c(png_temporal, rds_temporal)), add = TRUE)
  if (dir.exists(ruta_normalizada) || dir.exists(archivo_crominancia)) {
    stop("Una de las rutas de salida es una carpeta.", call. = FALSE)
  }

  guardar_matriz_gris(y_gris, png_temporal)
  saveRDS(crominancia, rds_temporal)

  y_guardada <- leer_matriz_gris(png_temporal)
  if (!all(y_guardada == y_gris)) {
    stop("El PNG guardado no coincide con la matriz de píxeles.", call. = FALSE)
  }
  rgb_recuperado <- reconstruir_color(y_guardada, rds_temporal)
  rgb_esperado <- array(c(rojo, verde, azul), dim = c(dim(y_gris), 3L))
  if (!all(rgb_recuperado == rgb_esperado)) {
    stop("La separación no permite recuperar exactamente los canales RGB.", call. = FALSE)
  }

  if (!file.rename(rds_temporal, archivo_crominancia)) {
    stop("No se pudo guardar ", archivo_crominancia, call. = FALSE)
  }
  if (!file.rename(png_temporal, ruta_normalizada)) {
    stop("No se pudo guardar ", ruta_normalizada, call. = FALSE)
  }

  list(
    ancho_orientado = dimensiones$width,
    alto_orientado = dimensiones$height,
    recorte_x = x,
    recorte_y = y,
    recorte_lado = lado
  )
}
