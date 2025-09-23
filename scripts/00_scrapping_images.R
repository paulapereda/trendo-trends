################################################################################
######## TREND0 — LISTADO → FICHA → IMG HD (todas las categorías) ##############
########  fallback tamaños + referer + fix "Locked" macOS + runner global ######
################################################################################
## OUT: images-raw/<categoria>/<subcategoria>/<producto>.webp|jpg
## LOG: outputs/logs/trendo_images_log.csv
## AUTORÍA: Paula Pereda Suárez
## Última actualización: 2025-09-23
################################################################################

suppressPackageStartupMessages({
  if (!require("pacman")) install.packages("pacman")
  pacman::p_load(
    rvest, httr2, xml2, stringr, stringi, dplyr, purrr, tibble, fs, readr, glue,
    chromote
  )
})

# ========================== Configuración general ==============================
ROOT_DIR  <- "images-raw"
LOG_DIR   <- fs::path("outputs", "logs")
DEBUG_DIR <- fs::path("outputs", "debug", "html")
UA_STR    <- "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/124.0.0.0 Safari/537.36"

PAUSE_MIN <- 0.4
PAUSE_MAX <- 1.1
VERBOSE   <- TRUE
DEBUG     <- TRUE

# ======= Opciones de captura (Opción 2 por defecto) ===========================
USE_OPEN_IN_NEW_TAB_SIM <- FALSE   # Opción 1 desactivada (Chromote)
USE_INTERACTIVE_ZOOM    <- FALSE   # Zoom desactivado
MIN_WIDTH_OK            <- 1200L   # (irrelevante si no hay zoom)

# Métricas del "navegador" (si activás Opción 1/zoom)
VIEWPORT_WIDTH  <- 2200L
VIEWPORT_HEIGHT <- 1600L
DEVICE_SCALE    <- 2              # DPR

# ======= Runner global (todas las categorías) =================================
MAX_PAGES_PER_CAT <- 50        # tope de páginas por subcategoría (ajustable)
MAX_PER_PAGE      <- Inf       # ej. 24 si querés topear productos por página
CAT_PAUSE_SEC     <- 2.0       # pausa entre subcategorías (buena ciudadanía)

fs::dir_create(ROOT_DIR)
fs::dir_create(LOG_DIR)
fs::dir_create(DEBUG_DIR)

LOG_FILE <- fs::path(LOG_DIR, "trendo_images_log.csv")
if (!fs::file_exists(LOG_FILE)) {
  write_csv(tibble(
    timestamp = character(), genero = character(),
    categoria = character(), subcategoria = character(),
    page = integer(), product_name = character(),
    img_url = character(), saved_path = character()
  ), LOG_FILE)
}

# =============================== Utilitarios ==================================
`%||%` <- function(a, b) if (!is.null(a)) a else b

slugify <- function(x) {
  x %>%
    stringi::stri_trans_general("Latin-ASCII") %>%
    stringr::str_to_lower() %>%
    stringr::str_replace_all("&", " y ") %>%
    stringr::str_replace_all("[^a-z0-9]+", "-") %>%
    stringr::str_replace_all("^-+|-+$", "") %>%
    stringr::str_squish()
}

pick_ext <- function(url) {
  u <- if (is.null(url)) "" else url
  u <- stringr::str_split(u, "\\?")[[1]][1]
  ext <- tolower(tools::file_ext(u))
  if (ext %in% c("webp","jpg","jpeg","png")) ext else "webp"
}

# === Helpers macOS (agresivo): quitar "Locked"/xattrs/flags en archivo y padres
is_macos <- function() tolower(Sys.info()[["sysname"]] %||% "") == "darwin"

.run_silent <- function(cmd, args) {
  try(suppressWarnings(system2(cmd, args, stdout = FALSE, stderr = FALSE)), silent = TRUE)
}

unlock_parents <- function(path, stop_at = normalizePath(ROOT_DIR, mustWork = FALSE)) {
  if (!is_macos()) return(invisible())
  cur <- normalizePath(fs::path_dir(path), mustWork = FALSE)
  stop_at <- try(normalizePath(stop_at, mustWork = FALSE), silent = TRUE)
  if (inherits(stop_at, "try-error")) stop_at <- cur
  repeat {
    if (!nzchar(cur) || cur == "/") break
    .run_silent("chflags", c("nouchg", cur))
    .run_silent("chflags", c("noschg",  cur))
    if (cur == stop_at) break
    nxt <- fs::path_dir(cur)
    if (identical(nxt, cur)) break
    cur <- nxt
  }
}

ensure_unlocked <- function(path) {
  if (!is_macos() || !fs::file_exists(path)) return(invisible(FALSE))
  unlock_parents(path)
  .run_silent("chflags", c("nouchg", path))
  .run_silent("chflags", c("noschg",  path))
  .run_silent("xattr",   c("-c", path))   # limpia todos los xattrs
  .run_silent("xattr",   c("-d", "com.apple.FinderInfo", path))
  .run_silent("xattr",   c("-d", "com.apple.quarantine", path))
  try(Sys.chmod(path, mode = "0644"), silent = TRUE)
  # “nudge” a Finder
  dirn <- fs::path_dir(path); base <- fs::path_file(path)
  tmp  <- fs::path(dirn, paste0(".", base, ".tmpunlock"))
  try({ file.rename(path, tmp); file.rename(tmp, path) }, silent = TRUE)
  invisible(TRUE)
}

# NORMALIZE vectorizada (acepta vector srcset)
normalize_url <- function(u) {
  u <- as.character(u); u <- as.vector(u)
  out <- rep(NA_character_, length(u)); if (!length(u)) return(out)
  ok <- !is.na(u) & nzchar(u); if (!any(ok)) return(out)
  x <- stringr::str_trim(u[ok])
  parts <- stringr::str_split_fixed(x, "\\s+", 2); x <- parts[, 1]
  x <- ifelse(stringr::str_starts(x, "//"), paste0("https:", x), x)
  x <- ifelse(!stringr::str_starts(x, "http"), paste0("https://", x), x)
  out[ok] <- x
  out
}

# SUBIR tamaño si el CDN usa /resized/<n>/ o ?w=<n> o ?width=<n>
upsize_url <- function(url, target = 2560L) {
  if (is.na(url) || !nzchar(url)) return(url)
  u <- url
  if (grepl("/resized/\\d+/", u)) {
    u <- sub("(/resized/)\\d+(/)", paste0("\\1", target, "\\2"), u)
  }
  if (grepl("([?&])w=\\d+", u)) {
    u <- sub("([?&]w=)\\d+", paste0("\\1", target), u)
  }
  if (grepl("([?&])width=\\d+", u)) {
    u <- sub("([?&]width=)\\d+", paste0("\\1", target), u)
  }
  u
}

debug_save_html <- function(url, html_txt, tag = "httr2") {
  if (!DEBUG || is.null(html_txt)) return(invisible())
  safe <- slugify(gsub("^https?://", "", url))
  f <- fs::path(DEBUG_DIR, paste0(substr(safe, 1, 160), "_", tag, ".html"))
  writeLines(html_txt, f, useBytes = TRUE)
  if (VERBOSE) message("DEBUG: HTML guardado en ", f)
}

append_log <- function(genero, cat, subcat, page, name, url, saved) {
  entry <- tibble::tibble(
    timestamp   = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    genero      = genero,
    categoria   = cat,
    subcategoria= subcat,
    page        = page,
    product_name= name,
    img_url     = ifelse(is.null(url) || is.na(url), "", url),
    saved_path  = ifelse(is.null(saved) || is.na(saved), "", saved)
  )
  readr::write_csv(entry, LOG_FILE, append = TRUE)
}

url_with_page <- function(base_url, page) {
  if (page <= 1) return(base_url)
  sep <- ifelse(grepl("\\?", base_url), "&", "?")
  paste0(base_url, sep, "p=", page)
}

unique_dest <- function(dir, slug, ext) {
  base <- fs::path(dir, paste0(slug, ".", ext))
  if (!fs::file_exists(base)) return(base)
  i <- 1L
  repeat {
    cand <- fs::path(dir, paste0(slug, "-", i, ".", ext))
    if (!fs::file_exists(cand)) return(cand)
    i <- i + 1L
  }
}

req_referer2 <- function(req, ref) {
  httr2::req_headers(req, Referer = ref)
}

req_retry2 <- function(req, tries = 4, backoff = ~ runif(1, 0.8, 1.6)) {
  argnames <- names(formals(httr2::req_retry))
  if ("max_tries" %in% argnames) {
    httr2::req_retry(req, max_tries = tries, backoff = backoff)
  } else if ("max_times" %in% argnames) {
    httr2::req_retry(req, max_times = tries, backoff = backoff)
  } else {
    httr2::req_retry(req)
  }
}

has_products <- function(doc) {
  if (is.null(doc)) return(FALSE)
  anchors <- rvest::html_elements(doc, xpath = "//a[.//h2 and (.//img or .//picture)]")
  length(anchors) > 0
}

# ============================ Chromote helpers ================================
safe_wait_load <- function(b, timeout_ms = 25000L, poll_ms = 200L) {
  t0 <- Sys.time()
  repeat {
    ok <- try(b$Runtime$evaluate("document.readyState"), silent = TRUE)
    state <- try(ok$result$value, silent = TRUE)
    if (!inherits(state, "try-error") && is.character(state) &&
        state %in% c("interactive", "complete")) break
    if (as.numeric(difftime(Sys.time(), t0, units = "secs")) * 1000 > timeout_ms) break
    Sys.sleep(poll_ms / 1000)
  }
}

# ============================== Fetchers ======================================
chromote_fetch_html <- function(url) {
  found <- try(chromote::find_chrome(), silent = TRUE)
  if (inherits(found, "try-error") || is.null(found)) {
    if (VERBOSE) message("DEBUG[chromote]: Chrome/Chromium no encontrado. Omitiendo fallback.")
    return(NULL)
  }
  b <- chromote::ChromoteSession$new(); on.exit(b$close(), add = TRUE)
  b$Network$enable()
  try(b$Network$setUserAgentOverride(userAgent = UA_STR), silent = TRUE)
  b$Page$navigate(url)
  safe_wait_load(b, timeout_ms = 20000L)
  Sys.sleep(1.2)
  try(b$Runtime$evaluate(expression = "window.scrollTo(0, document.body.scrollHeight)"), silent = TRUE)
  Sys.sleep(0.8)
  dom <- b$DOM$getDocument()
  out <- b$DOM$getOuterHTML(nodeId = dom$root$nodeId)
  html2 <- out$outerHTML
  debug_save_html(url, html2, tag = "chromote")
  tryCatch(xml2::read_html(html2), error = function(e) NULL)
}

get_page_html <- function(url) {
  Sys.sleep(runif(1, PAUSE_MIN, PAUSE_MAX))
  req <- httr2::request(url) %>%
    httr2::req_user_agent(UA_STR) %>%
    httr2::req_headers(
      "accept" = "text/html,application/xhtml+xml,application/xml;q=0.9,image/avif,image/webp,*/*;q=0.8",
      "accept-language" = "es-UY,es;q=0.9,en;q=0.7",
      "cache-control" = "no-cache",
      "pragma" = "no-cache",
      "upgrade-insecure-requests" = "1"
    ) %>%
    req_referer2("https://trendo.uy/buscar?genero=Mujer") %>%
    httr2::req_options(followlocation = TRUE) %>%
    httr2::req_timeout(30)
  req <- req_retry2(req, tries = 4)
  resp <- tryCatch(httr2::req_perform(req), error = function(e) NULL)
  
  if (!is.null(resp)) {
    status   <- httr2::resp_status(resp)
    html_txt <- tryCatch(httr2::resp_body_string(resp), error = function(e) NULL)
    if (VERBOSE) message(sprintf("DEBUG[httr2]: status=%s len=%s", status, ifelse(is.null(html_txt), 0L, nchar(html_txt))))
    debug_save_html(url, html_txt, tag = paste0("httr2_", status))
    
    if (status < 400 && !is.null(html_txt) && nzchar(html_txt)) {
      if (!grepl("Just a moment|Checking your browser|cf-browser-verification|Cloudflare", html_txt, ignore.case = TRUE)) {
        doc <- xml2::read_html(html_txt)
        if (has_products(doc)) {
          if (VERBOSE) message("DEBUG[httr2]: productos detectados ✓")
          return(doc)
        } else {
          if (VERBOSE) message("DEBUG[httr2]: sin anchors de producto, probamos Chromote…")
        }
      } else {
        if (VERBOSE) message("DEBUG[httr2]: intersticial anti-bot detectado, probamos Chromote…")
      }
    } else {
      if (VERBOSE) message("DEBUG[httr2]: status >= 400 o body vacío, probamos Chromote…")
    }
  } else {
    if (VERBOSE) message("DEBUG[httr2]: error en request, probamos Chromote…")
  }
  chromote_fetch_html(url)
}

# =================== Descarga de imágenes (Referer + fallback) =================
save_image <- function(url, dest, referer = "https://trendo.uy/") {
  if (fs::file_exists(dest)) return(TRUE)
  if (is.null(url) || is.na(url) || !nzchar(url)) return(FALSE)
  
  Sys.sleep(runif(1, PAUSE_MIN, PAUSE_MAX))
  req <- httr2::request(url) %>%
    httr2::req_user_agent(UA_STR) %>%
    httr2::req_headers(
      "accept" = "image/avif,image/webp,*/*",
      "referer" = referer
    ) %>%
    httr2::req_options(followlocation = TRUE) %>%
    httr2::req_timeout(60)
  
  req <- req_retry2(req, tries = 3, backoff = ~ runif(1, 0.7, 1.6))
  
  resp <- tryCatch(httr2::req_perform(req), error = function(e) NULL)
  if (is.null(resp)) {
    if (VERBOSE) message("      · GET FAIL (sin resp): ", url)
    return(FALSE)
  }
  
  st <- httr2::resp_status(resp)
  if (st >= 400) {
    if (VERBOSE) message("      · GET FAIL (", st, "): ", url)
    return(FALSE)
  }
  
  raw <- tryCatch(httr2::resp_body_raw(resp), error = function(e) NULL)
  if (is.null(raw) || length(raw) == 0) {
    if (VERBOSE) message("      · GET vacío: ", url)
    return(FALSE)
  }
  
  writeBin(raw, dest)
  ensure_unlocked(dest)   # ← desbloquea en macOS
  TRUE
}

download_with_size_fallback <- function(base_url, dest, referer = "https://trendo.uy/") {
  if (is.na(base_url) || !nzchar(base_url)) return(FALSE)
  sizes <- c(2560L, 1920L, 1600L, 1365L, 1280L, 1024L, 800L)
  candidates <- character(0)
  
  if (grepl("/resized/\\d+/", base_url)) {
    cands <- vapply(sizes, function(s)
      sub("(/resized/)\\d+(/)", paste0("\\1", s, "\\2"), base_url),
      FUN.VALUE = character(1))
    candidates <- c(cands, base_url)
  } else if (grepl("([?&])w=\\d+", base_url)) {
    cands <- vapply(sizes, function(s)
      sub("([?&]w=)\\d+", paste0("\\1", s), base_url),
      FUN.VALUE = character(1))
    candidates <- c(cands, base_url)
  } else if (grepl("([?&])width=\\d+", base_url)) {
    cands <- vapply(sizes, function(s)
      sub("([?&]width=)\\d+", paste0("\\1", s), base_url),
      FUN.VALUE = character(1))
    candidates <- c(cands, base_url)
  } else {
    candidates <- base_url
  }
  
  candidates <- unique(candidates)
  for (u in candidates) {
    ok <- save_image(u, dest, referer = referer)
    if (ok) return(TRUE)
  }
  FALSE
}

# ======================= Helpers para links e imágenes ========================
abs_url <- function(href) {
  if (is.null(href) || is.na(href) || !nzchar(href)) return(NA_character_)
  href <- stringr::str_trim(href)
  if (stringr::str_starts(href, "http")) return(href)
  paste0("https://trendo.uy", ifelse(stringr::str_starts(href, "/"), "", "/"), href)
}

parse_product_links <- function(html) {
  anchors <- rvest::html_elements(html, xpath = "//a[.//h2 and (.//img or .//picture)]")
  if (length(anchors) == 0) {
    return(tibble::tibble(product_name = character(), product_url = character()))
  }
  purrr::map_dfr(anchors, function(a) {
    nm   <- a %>% rvest::html_element("h2") %>% rvest::html_text2()
    href <- a %>% rvest::html_attr("href") %>% abs_url()
    if (is.na(nm) || !nzchar(nm) || is.na(href) || !nzchar(href)) {
      return(tibble::tibble(product_name = character(), product_url = character()))
    }
    tibble::tibble(product_name = stringr::str_squish(nm),
                   product_url   = href)
  }) %>%
    dplyr::distinct()
}

# ===== Opción 2 (pasiva): imagen hero + upsize a 2560 si el CDN lo permite ====
pick_detail_first_image_passive <- function(html) {
  if (is.null(html)) return(NA_character_)
  
  og <- rvest::html_element(html, "meta[property='og:image'], meta[property='og:image:secure_url']")
  if (!is.na(og)) {
    ogu <- rvest::html_attr(og, "content") |> normalize_url()
    ogu <- ogu[1]
    if (!is.na(ogu) && nzchar(ogu) && grepl("images\\.(trendo\\.uy)", ogu, ignore.case = TRUE)) {
      return(upsize_url(ogu))
    }
  }
  
  gallery_nodes <- rvest::html_elements(
    html,
    paste(
      "[class*='gallery'] img, [class*='Gallery'] img, [id*='gallery'] img,",
      "img[loading='eager'],",
      "figure img, div[class*='image'] img, div[class*='product'] img"
    )
  )
  if (length(gallery_nodes) == 0) {
    gallery_nodes <- rvest::html_elements(html, "img, source")
  }
  if (length(gallery_nodes) == 0) return(NA_character_)
  
  raws <- c(
    rvest::html_attr(gallery_nodes, "srcset"),
    rvest::html_attr(gallery_nodes, "src"),
    rvest::html_attr(gallery_nodes, "data-src"),
    rvest::html_attr(gallery_nodes, "data-original")
  )
  raws <- raws[!is.na(raws) & nzchar(raws)]
  if (!length(raws)) return(NA_character_)
  
  items <- unlist(strsplit(raws, ",\\s*"))
  items <- items[!is.na(items) & nzchar(items)]
  if (!length(items)) return(NA_character_)
  
  df <- tibble::tibble(raw = items) |>
    dplyr::mutate(
      part = stringr::str_split_fixed(raw, "\\s+", 2),
      url  = normalize_url(part[, 1]),
      desc = ifelse(is.na(part[, 2]), "", part[, 2])
    ) |>
    dplyr::filter(!is.na(url)) |>
    dplyr::filter(grepl("images\\.(trendo\\.uy)", url, ignore.case = TRUE)) |>
    dplyr::mutate(
      w = dplyr::if_else(stringr::str_detect(desc, "\\d+w"),
                         suppressWarnings(as.integer(stringr::str_extract(desc, "\\d+"))),
                         NA_integer_),
      resized = dplyr::if_else(stringr::str_detect(url, "/resized/\\d+/"),
                               suppressWarnings(as.integer(stringr::str_extract(url, "(?<=/resized/)\\d+(?=/)"))),
                               NA_integer_),
      pref = dplyr::coalesce(resized, w)
    )
  
  if (nrow(df) == 0) return(NA_character_)
  df <- df |>
    dplyr::arrange(dplyr::desc(pref), dplyr::desc(nchar(url))) |>
    dplyr::distinct(url, .keep_all = TRUE)
  
  upsize_url(df$url[1], target = 2560L)
}

# ===== Opción 1 (opcional): "Open image in new tab" con Chromote (currentSrc) ==
chromote_with_emulation <- function() {
  found <- try(chromote::find_chrome(), silent = TRUE)
  if (inherits(found, "try-error") || is.null(found)) return(NULL)
  b <- chromote::ChromoteSession$new()
  b$Network$enable()
  try(b$Network$setUserAgentOverride(userAgent = UA_STR), silent = TRUE)
  try({
    b$Emulation$setDeviceMetricsOverride(
      width  = VIEWPORT_WIDTH,
      height = VIEWPORT_HEIGHT,
      deviceScaleFactor = DEVICE_SCALE,
      mobile = FALSE
    )
  }, silent = TRUE)
  b
}

chromote_currentSrc_after_actions <- function(b, url, do_zoom = FALSE) {
  if (is.null(b)) return(NA_character_)
  b$Page$navigate(url)
  safe_wait_load(b, timeout_ms = 25000L)
  Sys.sleep(1.2)
  try(b$Runtime$evaluate(expression = "window.scrollTo(0, document.body.scrollHeight)"), silent = TRUE)
  Sys.sleep(0.8)
  try(b$Runtime$evaluate(expression = "window.scrollTo(0, 0)"), silent = TRUE)
  Sys.sleep(0.4)
  
  if (do_zoom) {
    js_click <- "
      (function(){
        const cand = document.querySelector(\"[class*='gallery'] img, img[loading='eager'], figure img, div[class*='image'] img, div[class*='product'] img\");
        if (cand) { cand.click(); return true; }
        const thumb = document.querySelector(\"[class*='thumb'] img, [class*='thumbnail'] img\");
        if (thumb) { thumb.click(); return true; }
        return false;
      })();
    "
    try(b$Runtime$evaluate(expression = js_click), silent = TRUE)
    Sys.sleep(1.0)
  }
  
  js_get <- "
    (function(){
      const img = document.querySelector(\"[class*='gallery'] img, img[loading='eager'], figure img, div[class*='image'] img, div[class*='product'] img\");
      if (!img) return null;
      return img.currentSrc || img.src || null;
    })();
  "
  val <- try(b$Runtime$evaluate(expression = js_get), silent = TRUE)
  out <- try(val$result$value %||% NA_character_, silent = TRUE)
  out <- as.character(out); if (!length(out)) out <- NA_character_
  normalize_url(out)[1]
}

get_image_url_open_in_new_tab_sim <- function(product_url) {
  b <- chromote_with_emulation(); on.exit({ if(!is.null(b)) b$close() }, add = TRUE)
  u1 <- chromote_currentSrc_after_actions(b, product_url, do_zoom = USE_INTERACTIVE_ZOOM)
  if (!is.na(u1) && nzchar(u1)) return(upsize_url(u1, target = 2560L))
  NA_character_
}

# ========== Orquestador: decide por opción 1 (simulada) o opción 2 (pasiva) ====
fetch_detail_best_image_url <- function(product_url) {
  if (USE_OPEN_IN_NEW_TAB_SIM) {
    u <- get_image_url_open_in_new_tab_sim(product_url)
    if (!is.na(u) && nzchar(u)) return(u)
  }
  html_det <- tryCatch(get_page_html(product_url), error = function(e) NULL)
  if (is.null(html_det)) return(NA_character_)
  u2 <- pick_detail_first_image_passive(html_det)
  
  if (!is.na(u2) && nzchar(u2)) {
    w <- NA_integer_
    if (grepl("/resized/\\d+/", u2)) {
      w <- suppressWarnings(as.integer(stringr::str_extract(u2, "(?<=/resized/)\\d+(?=/)")))
    } else if (grepl("[?&]w=\\d+", u2)) {
      w <- suppressWarnings(as.integer(stringr::str_extract(u2, "(?<=\\bw=)\\d+")))
    } else if (grepl("[?&]width=\\d+", u2)) {
      w <- suppressWarnings(as.integer(stringr::str_extract(u2, "(?<=\\bwidth=)\\d+")))
    }
    if (USE_INTERACTIVE_ZOOM && !is.na(w) && w < MIN_WIDTH_OK) {
      u3 <- get_image_url_open_in_new_tab_sim(product_url)
      if (!is.na(u3) && nzchar(u3)) return(u3)
    }
    return(u2)
  }
  
  if (USE_INTERACTIVE_ZOOM || USE_OPEN_IN_NEW_TAB_SIM) {
    u3 <- get_image_url_open_in_new_tab_sim(product_url)
    if (!is.na(u3) && nzchar(u3)) return(u3)
  }
  NA_character_
}

# ================= Runner: ficha → mejor imagen + descarga con fallback ========
run_subcategory_detail_first <- function(genero, categoria_root, subcategoria, base_url,
                                         max_pages = 2, max_per_page = Inf) {
  cat_slug  <- slugify(categoria_root)
  sub_slug  <- slugify(subcategoria)
  target_dir <- fs::path(ROOT_DIR, cat_slug, sub_slug)
  fs::dir_create(target_dir)
  if (is_macos()) {
    unlock_parents(target_dir)
    .run_silent("chflags", c("nouchg", target_dir))
    .run_silent("chflags", c("noschg",  target_dir))
    try(Sys.chmod(target_dir, "0755"), silent = TRUE)
  }
  
  if (VERBOSE) message(glue::glue("▶ [DETALLE] {categoria_root} / {subcategoria} — {base_url}"))
  
  prev_sig <- NULL
  for (p in seq_len(max_pages)) {
    urlp <- url_with_page(base_url, p)
    if (VERBOSE) message(glue::glue("  · Página {p} → {urlp}"))
    
    html_list <- tryCatch(get_page_html(urlp), error = function(e) NULL)
    if (is.null(html_list)) {
      if (VERBOSE) message("    (Listado no disponible; deteniendo)")
      break
    }
    
    links <- parse_product_links(html_list)
    if (nrow(links) == 0) {
      if (VERBOSE) message("    (Sin productos; deteniendo)")
      break
    }
    
    sig <- paste0(links$product_name[1], "||", links$product_url[1])
    if (!is.null(prev_sig) && identical(sig, prev_sig)) {
      if (VERBOSE) message("    (Página repetida -> fin)")
      break
    }
    prev_sig <- sig
    
    if (is.finite(max_per_page) && nrow(links) > max_per_page) {
      links <- dplyr::slice_head(links, n = max_per_page)
    }
    
    purrr::pwalk(links, function(product_name, product_url) {
      best_url <- fetch_detail_best_image_url(product_url)
      
      if (is.na(best_url) || !nzchar(best_url)) {
        if (VERBOSE) message(glue::glue("    - Sin imagen detectada: {product_name}"))
        append_log(genero, categoria_root, subcategoria, p, product_name, "", "")
        return(invisible())
      }
      
      name_slug <- slugify(product_name)
      ext  <- pick_ext(best_url)
      dest <- unique_dest(target_dir, name_slug, ext)
      ok   <- download_with_size_fallback(best_url, dest, referer = product_url)
      
      if (VERBOSE) message(glue::glue("    - {name_slug}.{ext}  [{ifelse(ok,'OK','FAIL')}]  <- {best_url}"))
      append_log(genero, categoria_root, subcategoria, p, product_name, best_url, ifelse(ok, dest, ""))
    })
  }
}

# ============================== Catálogo =======================================
cats <- tibble::tribble(
  ~genero,        ~categoria_root,     ~subcategoria,            ~url,
  # --- Partes de Arriba ---
  "Mujer",        "Partes de Arriba",  "Remeras",                "https://trendo.uy/buscar?genero=Mujer&categoria=Partes+de+Arriba+%3E+Remeras",
  "Mujer",        "Partes de Arriba",  "Blusas",                 "https://trendo.uy/buscar?genero=Mujer&categoria=Partes+de+Arriba+%3E+Blusas",
  "Mujer",        "Partes de Arriba",  "Tops",                   "https://trendo.uy/buscar?genero=Mujer&categoria=Partes+de+Arriba+%3E+Tops",
  "Mujer",        "Partes de Arriba",  "Musculosas",             "https://trendo.uy/buscar?genero=Mujer&categoria=Partes+de+Arriba+%3E+Musculosas",
  "Mujer",        "Partes de Arriba",  "Remeras Manga Larga",    "https://trendo.uy/buscar?genero=Mujer&categoria=Partes+de+Arriba+%3E+Remeras+Manga+Larga",
  "Mujer",        "Partes de Arriba",  "Chalecos",               "https://trendo.uy/buscar?genero=Mujer&categoria=Partes+de+Arriba+%3E+Chalecos",
  "Mujer",        "Partes de Arriba",  "Bodies",                 "https://trendo.uy/buscar?genero=Mujer&categoria=Partes+de+Arriba+%3E+Bodies",
  "Mujer",        "Partes de Arriba",  "Remeras Polo y Chombas", "https://trendo.uy/buscar?genero=Mujer&categoria=Partes+de+Arriba+%3E+Remeras+Polo+y+Chombas",
  "Mujer",        "Partes de Arriba",  "Corsets",                "https://trendo.uy/buscar?genero=Mujer&categoria=Partes+de+Arriba+%3E+Corsets",
  # --- Partes de Abajo ---
  "Mujer",        "Partes de Abajo",   "Pantalones",             "https://trendo.uy/buscar?genero=Mujer&categoria=Partes+de+Abajo+%3E+Pantalones",
  "Mujer",        "Partes de Abajo",   "Jeans",                  "https://trendo.uy/buscar?genero=Mujer&categoria=Partes+de+Abajo+%3E+Jeans",
  "Mujer",        "Partes de Abajo",   "Shorts",                 "https://trendo.uy/buscar?genero=Mujer&categoria=Partes+de+Abajo+%3E+Shorts",
  "Mujer",        "Partes de Abajo",   "Polleras",               "https://trendo.uy/buscar?genero=Mujer&categoria=Partes+de+Abajo+%3E+Polleras",
  "Mujer",        "Partes de Abajo",   "Minifaldas",             "https://trendo.uy/buscar?genero=Mujer&categoria=Partes+de+Abajo+%3E+Minifaldas",
  "Mujer",        "Partes de Abajo",   "Bermudas",               "https://trendo.uy/buscar?genero=Mujer&categoria=Partes+de+Abajo+%3E+Bermudas",
  "Mujer",        "Partes de Abajo",   "Joggings",               "https://trendo.uy/buscar?genero=Mujer&categoria=Partes+de+Abajo+%3E+Joggings",
  "Mujer",        "Partes de Abajo",   "Shorts Pollera",         "https://trendo.uy/buscar?genero=Mujer&categoria=Partes+de+Abajo+%3E+Shorts+Pollera",
  "Mujer",        "Partes de Abajo",   "Bombachas de Campo",     "https://trendo.uy/buscar?genero=Mujer&categoria=Partes+de+Abajo+%3E+Bombachas+de+Campo",
  # --- Abrigos ---
  "Mujer",        "Abrigos",           "Sweaters",               "https://trendo.uy/buscar?genero=Mujer&categoria=Abrigos+%3E+Sweaters",
  "Mujer",        "Abrigos",           "Camperas",               "https://trendo.uy/buscar?genero=Mujer&categoria=Abrigos+%3E+Camperas",
  "Mujer",        "Abrigos",           "Chaquetas",              "https://trendo.uy/buscar?genero=Mujer&categoria=Abrigos+%3E+Chaquetas",
  "Mujer",        "Abrigos",           "Sacos y Cardigans",      "https://trendo.uy/buscar?genero=Mujer&categoria=Abrigos+%3E+Sacos+y+Cardigans",
  "Mujer",        "Abrigos",           "Blazers",                "https://trendo.uy/buscar?genero=Mujer&categoria=Abrigos+%3E+Blazers",
  "Mujer",        "Abrigos",           "Buzos",                  "https://trendo.uy/buscar?genero=Mujer&categoria=Abrigos+%3E+Buzos",
  "Mujer",        "Abrigos",           "Chalecos",               "https://trendo.uy/buscar?genero=Mujer&categoria=Abrigos+%3E+Chalecos",
  "Mujer",        "Abrigos",           "Hoodies y Canguros",     "https://trendo.uy/buscar?genero=Mujer&categoria=Abrigos+%3E+Hoodies+y+Canguros",
  "Mujer",        "Abrigos",           "Ponchos y Ruanas",       "https://trendo.uy/buscar?genero=Mujer&categoria=Abrigos+%3E+Ponchos+y+Ruanas",
  "Mujer",        "Abrigos",           "Poleras",                "https://trendo.uy/buscar?genero=Mujer&categoria=Abrigos+%3E+Poleras",
  "Mujer",        "Abrigos",           "Camperas Puffer",        "https://trendo.uy/buscar?genero=Mujer&categoria=Abrigos+%3E+Camperas+Puffer",
  "Mujer",        "Abrigos",           "Kimonos",                "https://trendo.uy/buscar?genero=Mujer&categoria=Abrigos+%3E+Kimonos",
  # --- Vestidos y Monos ---
  "Mujer",        "Vestidos y Monos",  "Vestidos Cortos",        "https://trendo.uy/buscar?genero=Mujer&categoria=Vestidos+y+Monos+%3E+Vestidos+Cortos",
  "Mujer",        "Vestidos y Monos",  "Vestidos Largos",        "https://trendo.uy/buscar?genero=Mujer&categoria=Vestidos+y+Monos+%3E+Vestidos+Largos",
  "Mujer",        "Vestidos y Monos",  "Vestidos Midi",          "https://trendo.uy/buscar?genero=Mujer&categoria=Vestidos+y+Monos+%3E+Vestidos+Midi",
  "Mujer",        "Vestidos y Monos",  "Monos y Enteritos",      "https://trendo.uy/buscar?genero=Mujer&categoria=Vestidos+y+Monos+%3E+Monos+y+Enteritos",
  # --- Calzado ---
  "Mujer",        "Calzado",           "Championes",             "https://trendo.uy/buscar?genero=Mujer&categoria=Calzado+%3E+Championes",
  "Mujer",        "Calzado",           "Sandalias",              "https://trendo.uy/buscar?genero=Mujer&categoria=Calzado+%3E+Sandalias",
  "Mujer",        "Calzado",           "Botas",                  "https://trendo.uy/buscar?genero=Mujer&categoria=Calzado+%3E+Botas",
  "Mujer",        "Calzado",           "Zapatos",                "https://trendo.uy/buscar?genero=Mujer&categoria=Calzado+%3E+Zapatos",
  "Mujer",        "Calzado",           "Mocasines",              "https://trendo.uy/buscar?genero=Mujer&categoria=Calzado+%3E+Mocasines",
  "Mujer",        "Calzado",           "Chatitas y Ballerinas",  "https://trendo.uy/buscar?genero=Mujer&categoria=Calzado+%3E+Chatitas+y+Ballerinas",
  "Mujer",        "Calzado",           "Chancletas",             "https://trendo.uy/buscar?genero=Mujer&categoria=Calzado+%3E+Chancletas",
  "Mujer",        "Calzado",           "Alpargatas",             "https://trendo.uy/buscar?genero=Mujer&categoria=Calzado+%3E+Alpargatas",
  # --- Accesorios ---
  "Mujer",        "Accesorios",        "Carteras",               "https://trendo.uy/buscar?genero=Mujer&categoria=Accesorios+%3E+Carteras"
) %>%
  dplyr::rename(base_url = url)

# ================================ RUNNER GLOBAL ================================
safe_run <- function(genero, categoria_root, subcategoria, base_url) {
  try({
    run_subcategory_detail_first(
      genero         = genero,
      categoria_root = categoria_root,
      subcategoria   = subcategoria,
      base_url       = base_url,
      max_pages      = MAX_PAGES_PER_CAT,
      max_per_page   = MAX_PER_PAGE
    )
  }, silent = TRUE)
  
  if (VERBOSE) message(glue::glue("⏸ Pausa {CAT_PAUSE_SEC}s antes de la próxima subcategoría…"))
  Sys.sleep(CAT_PAUSE_SEC)
  invisible(TRUE)
}

# ejecuta todas las filas del tibble 'cats'
purrr::pwalk(cats, safe_run)

# ls -lO@ "ruta/al/archivo.webp"
# xattr -l "ruta/al/archivo.webp"