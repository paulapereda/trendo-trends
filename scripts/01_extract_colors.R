################################################################################
######################## FASHION TRENDS — R PIPELINE (SAFE) ####################
################################################################################
## PROPÓSITO  Detectar (1) colores tendencia (con fondo removido)
## ENFOQUE    R + rembg CLI (subproceso) para remover fondo; kmeans + X11 para color
## MODO SAFE  Limita hilos y usa CLI externa: si falla una imagen, no cae R
## ENTRADA    images-raw/**  → procesa SOLO carpetas hoja (mínima carpeta detectable)
## SALIDA     outputs/tables/colors_<leaf>.csv + colors_all.csv
################################################################################

# ==== Límite de hilos (antes de cargar librerías) ==============================
Sys.setenv(
  OMP_NUM_THREADS = "1",
  MKL_NUM_THREADS = "1",
  OPENBLAS_NUM_THREADS = "1",
  NUMEXPR_NUM_THREADS = "1",
  VECLIB_MAXIMUM_THREADS = "1",
  ORT_NUM_THREADS = "1",
  MAGICK_THREAD_LIMIT = "1",
  PYTHONNOUSERSITE = "1"
)

# ==== Paquetes R ===============================================================
if (!requireNamespace("pacman", quietly = TRUE)) install.packages("pacman")
pacman::p_load(
  tidyverse, magrittr, here, fs, glue, janitor,
  magick, farver, reticulate, progress, jsonlite
)

# ==== Paths ====================================================================
root_raw   <- here::here("images-raw")
out_tables <- here::here("outputs", "tables")
out_logs   <- here::here("outputs", "logs")
work_dir   <- here::here("outputs", "work")
fs::dir_create(out_tables); fs::dir_create(out_logs); fs::dir_create(work_dir)

# ==== Setup rembg CLI (venv 'fashion' o conda fallback) ========================
rembg_ready <- FALSE
rembg_bin   <- NA_character_

setup_rembg <- function() {
  candidates <- c(
    "/Library/Frameworks/Python.framework/Versions/3.11/bin/python3.11",
    "/opt/homebrew/bin/python3.11",
    "/usr/local/bin/python3.11"
  )
  py311 <- candidates[file.exists(candidates)][1]
  
  # Ruta A: venv 'fashion'
  if (!is.na(py311)) {
    try({
      try(reticulate::virtualenv_remove("fashion", confirm = FALSE), silent = TRUE)
      reticulate::virtualenv_create("fashion", python = py311)
      reticulate::use_virtualenv("fashion", required = TRUE)
      reticulate::py_run_string("
import sys, subprocess
def pip(*a): subprocess.check_call([sys.executable,'-m','pip',*a])
pip('install','--upgrade','pip','setuptools','wheel')
try: pip('uninstall','-y','numba','llvmlite')
except Exception: pass
pip('install','--upgrade','--force-reinstall','--no-cache-dir','numpy==1.26.4')
pip('install','--upgrade','pillow==10.4.0')
try: pip('install','onnxruntime-silicon==1.16.3')
except Exception: pass
pip('install','rembg==2.0.56')
")
      cand <- fs::path_expand("~/.virtualenvs/fashion/bin/rembg")
      if (fs::file_exists(cand)) return(cand)
    }, silent = TRUE)
  }
  
  # Ruta B: conda
  try({
    if (is.null(reticulate::conda_binary())) reticulate::install_miniconda()
    reticulate::conda_create(envname = "fashion311", packages = "python=3.11", channel = "conda-forge")
    reticulate::use_condaenv("fashion311", required = TRUE)
    reticulate::conda_install("fashion311", c("onnxruntime=1.16.3","numpy=1.26.4","pillow"), channel = "conda-forge")
    reticulate::py_run_string("
import sys, subprocess
subprocess.check_call([sys.executable,'-m','pip','install','rembg==2.0.56'])
")
    cand <- fs::path_expand("~/Library/r-miniconda/envs/fashion311/bin/rembg")
    if (fs::file_exists(cand)) return(cand)
  }, silent = TRUE)
  
  # PATH
  wh <- Sys.which("rembg")
  if (nzchar(wh)) return(unname(wh))
  NA_character_
}

rembg_bin <- setup_rembg()
if (!is.na(rembg_bin) && fs::file_exists(rembg_bin)) {
  rembg_ready <- TRUE
  message("[ok] rembg CLI: ", rembg_bin)
} else {
  warning("No se encontró/instaló 'rembg' CLI. El pipeline seguirá SIN remover fondo.")
}

# ==== Helpers de imagen ========================================================

# Asegurar PNG (lee .webp/.jpg/.png y escribe PNG en work_dir)
ensure_png <- function(path) {
  ext <- tolower(fs::path_ext(path))
  out <- if (ext == "png") here::here(work_dir, fs::path_file(path))
  else here::here(work_dir, paste0(fs::path_ext_remove(fs::path_file(path)), ".png"))
  if (!fs::file_exists(out)) {
    magick::image_read(path) %>% magick::image_write(out, format = "png")
  }
  out
}

# Remover fondo vía rembg CLI (subproceso)
.find_rembg <- local({
  cache <- NULL
  function() {
    if (!is.null(cache) && fs::file_exists(cache)) return(cache)
    cand <- c(
      rembg_bin,
      fs::path_expand("~/.virtualenvs/fashion/bin/rembg"),
      fs::path_expand("~/Library/r-miniconda/envs/fashion311/bin/rembg"),
      Sys.which("rembg")
    )
    cand <- cand[!is.na(cand) & cand != "" & fs::file_exists(cand)]
    if (!length(cand)) stop("No encuentro 'rembg' CLI. Revisá el setup.")
    cache <<- cand[[1]]; cache
  }
})

remove_bg_png <- function(png_path) {
  out <- here::here(work_dir, paste0(fs::path_ext_remove(fs::path_file(png_path)), "_nofg.png"))
  if (fs::file_exists(out)) return(out)
  if (!rembg_ready) return(png_path)
  
  rembg_exec <- tryCatch(.find_rembg(), error = function(e) NA_character_)
  if (is.na(rembg_exec)) return(png_path)
  
  res <- tryCatch(
    system2(rembg_exec, args = c("p", png_path, out), stdout = TRUE, stderr = TRUE, wait = TRUE),
    error = function(e) e
  )
  if (inherits(res, "error") || !fs::file_exists(out)) {
    readr::write_csv(
      tibble(file = png_path, error = paste(res, collapse = " | "), time = Sys.time()),
      here::here(out_logs, "trendo_images_log.csv"),
      append = file.exists(here::here(out_logs, "trendo_images_log.csv"))
    )
    return(png_path)
  }
  out
}

# Paleta dominante (k-means) + nombres X11 (CIE2000) — CORREGIDO HEX → INT
palette_from_image <- function(img_path, k = 10) {
  set.seed(42)
  img <- magick::image_read(img_path) %>% magick::image_resize("192x192!")
  arr <- magick::image_data(img, channels = "rgb")
  # arr viene en hex ("00".."FF"): convertir con strtoi(..., 16L)
  R <- matrix(strtoi(arr[1,,], 16L), ncol = ncol(arr[1,,]))
  G <- matrix(strtoi(arr[2,,], 16L), ncol = ncol(arr[2,,]))
  B <- matrix(strtoi(arr[3,,], 16L), ncol = ncol(arr[3,,]))
  mat <- cbind(as.vector(R), as.vector(G), as.vector(B))
  
  # Quitar negros casi puros (posible fondo)
  keep <- !(mat[,1] < 5 & mat[,2] < 5 & mat[,3] < 5)
  mat  <- mat[keep, , drop = FALSE]
  
  if (!nrow(mat)) return(tibble(hex=NA_character_, name=NA_character_, pct=NA_real_))
  if (nrow(mat) < k) k <- max(1, floor(nrow(mat)/2))
  
  km <- stats::kmeans(mat, centers = k, nstart = 5)
  centers <- km$centers
  sizes   <- as.numeric(table(km$cluster))
  pct     <- sizes / sum(sizes)
  hex     <- rgb(centers[,1], centers[,2], centers[,3], maxColorValue = 255)
  
  # Nombres por X11 más cercano (en Lab, distancia CIE2000)
  name_by_nearest_x11 <- local({
    x11_names <- grDevices::colors()
    x11_rgb   <- t(grDevices::col2rgb(x11_names))   # 0..255
    x11_lab   <- farver::convert_colour(x11_rgb, from = "rgb", to = "lab")
    function(hex_vec) {
      if (length(hex_vec) == 0) return(character(0))
      rgb_mat <- t(col2rgb(hex_vec))
      lab     <- farver::convert_colour(rgb_mat, from = "rgb", to = "lab")
      nn_idx  <- apply(lab, 1, function(row) {
        d <- farver::compare_colour(matrix(row, 1), x11_lab, from = "lab", method = "CIE2000")
        which.min(d)
      })
      x11_names[nn_idx]
    }
  })
  
  tibble(hex = hex, name = name_by_nearest_x11(hex), pct = pct) %>%
    arrange(desc(pct))
}

# ==== Clasificación por ruta ===================================================
parse_labels <- function(path) {
  rel <- fs::path_rel(path, start = root_raw)
  parts <- fs::path_split(rel)[[1]]
  category    <- parts[1]
  subcategory <- if (length(parts) >= 3) parts[2] else NA_character_
  if (!is.na(category) && tolower(category) == "calzado") {
    kind <- "accessory"; cls <- "shoe"
  } else if (!is.na(category) && tolower(category) == "accesorios" &&
             !is.na(subcategory) && tolower(subcategory) == "carteras") {
    kind <- "accessory"; cls <- "handbag"
  } else {
    kind <- "main"; cls <- paste0(category, if (!is.na(subcategory)) paste0("/", subcategory) else "")
  }
  list(category = category, subcategory = subcategory, kind = kind, cls = cls, rel = rel)
}

# ==== Procesamiento ============================================================
process_image_colors <- function(img_path, k = 8) {
  labs <- parse_labels(img_path)
  png  <- ensure_png(img_path)
  nobg <- remove_bg_png(png)
  pal  <- palette_from_image(nobg, k = k) %>% dplyr::mutate(rank = dplyr::row_number())
  tibble(
    file        = fs::path_file(img_path),
    rel_path    = labs$rel,
    category    = labs$category,
    subcategory = labs$subcategory,
    kind        = labs$kind,
    cls         = labs$cls,
    color_rank  = pal$rank,
    hex         = pal$hex,
    name        = pal$name,
    pct         = pal$pct
  )
}

process_folder <- function(dir_path, k = 8) {
  imgs <- fs::dir_ls(dir_path, recurse = FALSE, type = "file",
                     regexp = "\\.(jpg|jpeg|png|webp)$")
  if (length(imgs) == 0) return(tibble())
  pb <- progress::progress_bar$new(total = length(imgs),
                                   format = "[:bar] :current/:total :percent :eta")
  out <- purrr::map_dfr(imgs, function(p){
    pb$tick()
    ans <- tryCatch(process_image_colors(p, k),
                    error = function(e){
                      readr::write_csv(
                        tibble(file = p, error = conditionMessage(e), time = Sys.time()),
                        here::here(out_logs, "trendo_images_log.csv"),
                        append = file.exists(here::here(out_logs, "trendo_images_log.csv"))
                      )
                      tibble()
                    })
    gc()
    ans
  })
  rel  <- fs::path_rel(dir_path, start = root_raw) %>% stringr::str_replace_all("[/\\\\]", "-")
  csvp <- here::here(out_tables, glue::glue("colors_{rel}.csv"))
  readr::write_csv(out, csvp)
  out
}

# Carpeta hoja (mínima carpeta detectable)
run_by_folder <- function(k = 8, only_under = NULL) {
  base <- if (is.null(only_under)) root_raw else here::here(root_raw, only_under)
  if (!fs::dir_exists(base)) stop("No existe la carpeta base: ", base)
  all_dirs <- fs::dir_ls(base, recurse = TRUE, type = "directory")
  is_leaf <- function(d) length(fs::dir_ls(d, type = "directory")) == 0
  leaf_dirs <- all_dirs[vapply(all_dirs, is_leaf, logical(1))]
  if (length(leaf_dirs) == 0 && is_leaf(base)) leaf_dirs <- base
  
  res_all <- tibble()
  for (sub in leaf_dirs) {
    message("Procesando leaf: ", fs::path_rel(sub, start = root_raw))
    chunk <- process_folder(sub, k = k)
    res_all <- dplyr::bind_rows(res_all, chunk)
    gc()
  }
  res_all
}

# ==== MAIN =====================================================================
if (sys.nframe() == 0) {
  data <- run_by_folder(k = 5)  # subí a 10 si va fluido
  readr::write_csv(data, here::here(out_tables, "colors_all.csv"))
  saveRDS(data, here::here(out_tables, "colors_all.rds"))
  message("[ok] data lista: ", scales::comma(nrow(data)), " filas → outputs/tables/colors_all.*")
}
