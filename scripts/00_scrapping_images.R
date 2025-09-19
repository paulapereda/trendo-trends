################################################################################
####################### TREND0 SCRAPER — IMÁGENES POR CATEGORÍA ################
################################################################################
## AUTORÍA           Paula Pereda Suárez
## OBJETIVO          Descargar imágenes por categoría/subcategoría de
##                   https://trendo.uy/buscar?genero=Mujer, creando la estructura
##                   images-raw/<categoria>/<subcategoria>/ y registrando un log.
## ÚLTIMA ACTUALIZ.  2025-09-13
################################################################################

suppressPackageStartupMessages({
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
MAX_PAGES_FALLBACK <- 600
VERBOSE <- TRUE
DEBUG   <- TRUE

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

normalize_url <- function(u) {
  if (is.null(u) || is.na(u) || !nzchar(u)) return(NA_character_)
  u <- stringr::str_trim(u)
  # si viene de srcset ("url 640w"), me quedo con la 1ª "columna"
  parts <- stringr::str_split_fixed(u, "\\s+", 2)
  u <- parts[, 1]
  if (stringr::str_starts(u, "//")) u <- paste0("https:", u)
  if (!stringr::str_starts(u, "http")) u <- paste0("https://", u)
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
  saved2 <- if (is.null(saved) || is.na(saved)) "" else saved
  entry <- tibble::tibble(
    timestamp   = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    genero      = genero,
    categoria   = cat,
    subcategoria= subcat,
    page        = page,
    product_name= name,
    img_url     = url,
    saved_path  = saved2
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

# --- shim para Referer (httr2 no tiene req_referer) ---
req_referer2 <- function(req, ref) {
  httr2::req_headers(req, Referer = ref)
}

# ==================== Compatibilidad httr2::req_retry ==========================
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

# ============================== Fetchers ======================================
has_products <- function(doc) {
  if (is.null(doc)) return(FALSE)
  # buscamos anchors con H2 + IMG debajo (cards de producto)
  anchors <- rvest::html_elements(doc, xpath = "//a[.//h2 and (.//img or .//picture)]")
  length(anchors) > 0
}

# Parser robusto: anchors con <h2> y <img> (independiente de /producto/)
parse_products <- function(html) {
  anchors <- rvest::html_elements(html, xpath = "//a[.//h2 and (.//img or .//picture)]")
  if (length(anchors) == 0) {
    return(tibble::tibble(product_name = character(), img_url = character()))
  }
  
  purrr::map_dfr(anchors, function(a) {
    nm <- a %>% rvest::html_element("h2") %>% rvest::html_text2()
    if (is.na(nm) || !nzchar(nm)) return(tibble::tibble(product_name = character(), img_url = character()))
    
    # Buscar imágenes dentro del anchor (img y source por si usan <picture>)
    imgs <- rvest::html_elements(a, "img, source")
    urls <- c(
      rvest::html_attr(imgs, "srcset"),
      rvest::html_attr(imgs, "src"),
      rvest::html_attr(imgs, "data-src"),
      rvest::html_attr(imgs, "data-original")
    )
    urls <- urls[!is.na(urls) & nzchar(urls)]
    
    if (length(urls)) {
      # si viene de srcset, me quedo con la 1ª URL
      parts <- stringr::str_split_fixed(urls, "\\s+", 2)
      urls  <- parts[, 1]
      # candidatas aceptables (host de imágenes o absolutas)
      urls <- urls[
        grepl("images\\.(trendo\\.uy)", urls, ignore.case = TRUE) |
          grepl("/resized/", urls, ignore.case = TRUE) |
          grepl("^//", urls) |
          grepl("^https?://", urls)
      ]
    }
    
    url <- if (length(urls) >= 1) normalize_url(urls[1]) else NA_character_
    tibble::tibble(
      product_name = stringr::str_squish(nm),
      img_url      = url
    )
  }) %>%
    dplyr::filter(!is.na(img_url), !is.na(product_name), nzchar(product_name)) %>%
    dplyr::distinct()
}

# Fallback con navegador real (Chromote)
chromote_fetch_html <- function(url) {
  # ¿Existe Chrome?
  found <- try(chromote::find_chrome(), silent = TRUE)
  if (inherits(found, "try-error") || is.null(found)) {
    if (VERBOSE) message("DEBUG[chromote]: Chrome/Chromium no encontrado. Omitiendo fallback.")
    return(NULL)
  }
  
  b <- chromote::ChromoteSession$new()
  on.exit(b$close(), add = TRUE)
  
  b$Network$enable()
  try(b$Network$setUserAgentOverride(userAgent = UA_STR), silent = TRUE)
  
  b$Page$navigate(url)
  b$wait_for("Page.loadEventFired", timeout = 20000)
  Sys.sleep(1.2)
  try(b$Runtime$evaluate(expression = "window.scrollTo(0, document.body.scrollHeight)"), silent = TRUE)
  Sys.sleep(0.8)
  
  dom <- b$DOM$getDocument()
  out <- b$DOM$getOuterHTML(nodeId = dom$root$nodeId)
  html2 <- out$outerHTML
  debug_save_html(url, html2, tag = "chromote")
  tryCatch(xml2::read_html(html2), error = function(e) NULL)
}

# Request principal (httr2) + fallback Chromote si hace falta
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
      # si no hay anti-bot evidente, intentamos parsear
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
  
  # Fallback navegador
  chromote_fetch_html(url)
}

# Descargar imagen binaria
save_image <- function(url, dest) {
  if (fs::file_exists(dest)) return(TRUE)
  if (is.null(url) || is.na(url) || !nzchar(url)) return(FALSE)
  Sys.sleep(runif(1, PAUSE_MIN, PAUSE_MAX))
  
  req <- httr2::request(url) %>%
    httr2::req_user_agent(UA_STR) %>%
    httr2::req_timeout(60)
  req <- req_retry2(req, tries = 3, backoff = ~ runif(1, 0.7, 1.6))
  
  resp <- tryCatch(httr2::req_perform(req), error = function(e) NULL)
  if (is.null(resp)) return(FALSE)
  raw <- tryCatch(httr2::resp_body_raw(resp), error = function(e) NULL)
  if (is.null(raw) || length(raw) == 0) return(FALSE)
  writeBin(raw, dest)
  TRUE
}

# ============================= Catálogo =======================================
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

# =============================== Runner =======================================
run_subcategory <- function(genero, categoria_root, subcategoria, base_url) {
  cat_slug  <- slugify(categoria_root)
  sub_slug  <- slugify(subcategoria)
  target_dir <- fs::path(ROOT_DIR, cat_slug, sub_slug)
  fs::dir_create(target_dir)
  
  if (VERBOSE) message(glue::glue("▶ {categoria_root} / {subcategoria} — {base_url}"))
  
  prev_sig <- NULL
  for (p in 1:MAX_PAGES_FALLBACK) {
    urlp <- url_with_page(base_url, p)
    if (VERBOSE) message(glue::glue("  · Página {p} → {urlp}"))
    
    html <- tryCatch(get_page_html(urlp), error = function(e) NULL)
    if (is.null(html)) {
      if (VERBOSE) message("    (Página no disponible; deteniendo)")
      break
    }
    
    prods <- parse_products(html)
    if (nrow(prods) == 0) {
      if (VERBOSE) message("    (Sin productos; deteniendo)")
      break
    }
    
    sig <- paste0(prods$product_name[1], "||", prods$img_url[1])
    if (!is.null(prev_sig) && identical(sig, prev_sig)) {
      if (VERBOSE) message("    (Página repetida -> fin)")
      break
    }
    prev_sig <- sig
    
    purrr::pwalk(prods, function(product_name, img_url) {
      name_slug <- slugify(product_name)
      ext  <- pick_ext(img_url)
      dest <- unique_dest(target_dir, name_slug, ext)
      ok   <- save_image(img_url, dest)
      if (VERBOSE) message(glue::glue("    - {name_slug}.{ext} [{ifelse(ok, 'OK', 'FAIL')}]"))
      append_log(genero, categoria_root, subcategoria, p, product_name, img_url, ifelse(ok, dest, ""))
    })
  }
}

# ============================== PRUEBA RÁPIDA =================================
# 1) ¿httr2 funcionando y selector correcto? Probamos 1 página de "Remeras"
if (interactive()) {
  test_url <- "https://trendo.uy/buscar?genero=Mujer&categoria=Partes+de+Arriba+%3E+Remeras"
  doc <- get_page_html(test_url)
  if (is.null(doc)) {
    message("RESULT: get_page_html devolvió NULL (revisá outputs/debug/html/*)")
  } else {
    df <- parse_products(doc)
    message("RESULT: productos detectados: ", nrow(df))
    print(head(df, 5))
  }
}

# ================================ EJECUCIÓN ===================================
# Para correr TODO: descomentá esta línea
purrr::pwalk(cats, run_subcategory)

# Para arrancar por una sola subcategoría, por ejemplo "Remeras":
# cats %>% dplyr::filter(subcategoria == "Remeras") %>% purrr::pwalk(run_subcategory)
