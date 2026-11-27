# =============================================================================
# Construir Base de datos
# Construccion de la base panel armonizada EPH / EPHC - Paraguay (2002-2025)
# =============================================================================

suppressPackageStartupMessages({
  library(haven)
  library(janitor)
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(purrr)
})

proj_dir <- normalizePath(getwd())

# -----------------------------------------------------------------------------
# 0. Utilidades
# -----------------------------------------------------------------------------
limpiar_nombres <- function(df) {
  df <- janitor::clean_names(df)
  names(df) <- tolower(names(df))
  df
}

primer_presente <- function(nms, alternativas) {
  hit <- alternativas[alternativas %in% nms]
  if (length(hit) == 0) return(NA_character_)
  hit[1]
}

como_num <- function(x) {
  if (is.null(x)) return(NULL)
  suppressWarnings(as.numeric(haven::zap_labels(x)))
}

norm_txt <- function(x) {
  x <- iconv(as.character(x), from = "", to = "ASCII//TRANSLIT")
  x <- tolower(x)
  x <- gsub("[^a-z0-9]+", " ", x)
  trimws(x)
}

etiqueta_var <- function(x) {
  l <- attr(x, "label")
  if (is.null(l)) "" else as.character(l)
}

primer_por_etiqueta <- function(df, patrones, prefijo = NULL) {
  for (nm in names(df)) {
    if (!is.null(prefijo) && !startsWith(nm, prefijo)) next
    et <- norm_txt(etiqueta_var(df[[nm]]))
    if (nzchar(et) && any(grepl(paste(patrones, collapse = "|"), et))) return(nm)
  }
  NA_character_
}

DEPTO_MAP <- c(
  "0"  = "asuncion",        "1"  = "concepcion",  "2"  = "san_pedro",
  "3"  = "cordillera",      "4"  = "guaira",      "5"  = "caaguazu",
  "6"  = "caazapa",         "7"  = "itapua",      "8"  = "misiones",
  "9"  = "paraguari",       "10" = "alto_parana", "11" = "central",
  "12" = "neembucu",        "13" = "amambay",     "14" = "canindeyu",
  "15" = "presidente_hayes","16" = "boqueron",    "17" = "alto_paraguay"
)

# =============================================================================
# PASO 2: FUNCION DE UNION (MERGE)  
# =============================================================================
unir_bases_anio <- function(archivo_personas, archivo_vivienda,
                            ruta = proj_dir, verbose = TRUE) {
  
  p <- limpiar_nombres(haven::read_sav(file.path(ruta, archivo_personas)))
  v <- limpiar_nombres(haven::read_sav(file.path(ruta, archivo_vivienda)))
  
  per_key <- primer_presente(names(p), c("upm", "ncontrol"))
  viv_key <- primer_presente(names(v), c("upm", "ncontrol"))
  if (is.na(per_key) || is.na(viv_key))
    stop("No se encontro llave upm/ncontrol")
  
  if (viv_key != per_key) {
    names(v)[names(v) == viv_key] <- per_key
  }
  
  llaves <- c(per_key, "nvivi", "nhoga")
  faltan <- setdiff(llaves, names(v))
  if (length(faltan)) stop("Faltan llaves en vivienda: ", paste(faltan, collapse = ", "))
  
  # Geografia: departamento, distrito y area
  geo_candidates <- c("depdis", "dptorep", "dpto", "departamento", "distrito", "distri", "area")
  geo_present <- intersect(geo_candidates, names(v))
  if (verbose) message("   geo en vivienda: ", paste(geo_present, collapse = ", "))
  
  v_geo <- v %>%
    select(any_of(c(llaves, geo_present))) %>%
    distinct(!!!rlang::syms(llaves), .keep_all = TRUE)
  
  # Renombrados estrictos
  if ("depdis" %in% names(v_geo))   names(v_geo)[names(v_geo) == "depdis"]   <- "dist_code2"
  if ("dptorep" %in% names(v_geo))  names(v_geo)[names(v_geo) == "dptorep"]  <- "dptorep_viv"
  if ("dpto" %in% names(v_geo))     names(v_geo)[names(v_geo) == "dpto"]     <- "dpto_viv"
  if ("distrito" %in% names(v_geo)) names(v_geo)[names(v_geo) == "distrito"] <- "distrito_viv"
  if ("area" %in% names(v_geo))     names(v_geo)[names(v_geo) == "area"]     <- "area_viv"
  
  df <- dplyr::left_join(p, v_geo, by = llaves)
  
  if (verbose) {
    n_match <- mean(!is.na(df$dist_code2)) * 100
    message(sprintf("   filas=%d  match distrito=%.1f%%", nrow(df), n_match))
  }
  df
}

# =============================================================================
# PASO 3: HOMOLOGACION Y ARMONIZACION
# =============================================================================
procesar_ephc_anio <- function(anio, df_unido) {
  nms <- names(df_unido)
  n <- nrow(df_unido)
  
  # --- 3.1 HORAS DE TRABAJO ---
  horas <- rep(NA_real_, n)
  for (v in intersect(c("horabco", "horabc", "horab", "b06"), nms)) {
    x <- como_num(df_unido[[v]])
    if (is.null(x)) next
    fill <- is.na(horas) & !is.na(x) & x > 0
    horas[fill] <- x[fill]
  }
  diarias <- intersect(c("b03lu", "b03ma", "b03mi", "b03ju", "b03vi", "b03sa", "b03do"), nms)
  if (length(diarias)) {
    m <- sapply(df_unido[diarias], como_num)
    if (is.null(dim(m))) m <- matrix(m, ncol = length(diarias))
    suma_diaria <- rowSums(m, na.rm = TRUE)
    suma_diaria[apply(is.na(m), 1, all)] <- NA
    fill <- is.na(horas) & !is.na(suma_diaria) & suma_diaria > 0
    horas[fill] <- suma_diaria[fill]
  }
  df_unido$horas <- horas
  df_unido$log_horas <- log1p(df_unido$horas)
  
  # --- 3.2 EXPOSICION AGRO ---
  rama <- primer_presente(nms, c("rama_pea", "a14rec", "a14", "p27"))
  ocup <- primer_presente(nms, c("ocup_pea", "a13rec", "a13", "p26"))
  
  codigos_agro <- function(x, patrones) {
    l <- attr(x, "labels")
    if (is.null(l)) return(integer(0))
    as.integer(l[grepl(paste(patrones, collapse = "|"), names(l), ignore.case = TRUE)])
  }
  rama_chr <- if (!is.na(rama)) as.character(como_num(df_unido[[rama]])) else rep(NA_character_, n)
  ocup_chr <- if (!is.na(ocup)) as.character(como_num(df_unido[[ocup]])) else rep(NA_character_, n)
  
  rama_agro_codes <- if (!is.na(rama)) codigos_agro(df_unido[[rama]], "agricultura") else integer(0)
  ocup_agro_codes <- if (!is.na(ocup)) codigos_agro(df_unido[[ocup]], c("agropec", "agricult")) else integer(0)
  
  es_rama_agro <- if (length(rama_agro_codes)) rama_chr %in% as.character(rama_agro_codes) else (!is.na(rama_chr) & startsWith(rama_chr, "1"))
  es_ocup_agro <- if (length(ocup_agro_codes)) ocup_chr %in% as.character(ocup_agro_codes) else (!is.na(ocup_chr) & startsWith(ocup_chr, "6"))
  
  df_unido$agro <- as.integer(es_rama_agro | es_ocup_agro)
  df_unido$rama_agro <- as.integer(es_rama_agro)
  
  # --- 3.3 GEOGRAFIA ---
  dept_code <- rep(NA_integer_, n)
  if ("dist_code2" %in% nms) {
    dept_code <- as.integer(floor(como_num(df_unido$dist_code2) / 100))
  }
  if ("dpto_viv" %in% nms) {
    alt <- as.integer(como_num(df_unido$dpto_viv))
    dept_code[is.na(dept_code)] <- alt[is.na(dept_code)]
  }
  df_unido$dept_code <- dept_code
  df_unido$dept_norm <- unname(DEPTO_MAP[as.character(dept_code)])
  
  # --- 3.4 CONTROLES INDIVIDUALES ---
  edad_v <- primer_presente(nms, c("p02", "edad", "p03"))
  df_unido$edad <- if (!is.na(edad_v)) como_num(df_unido[[edad_v]]) else NA_real_
  
  sexo <- rep(NA_integer_, n)
  for (v in intersect(c("p06", "p05"), nms)) {
    x <- como_num(df_unido[[v]])
    if (is.null(x)) next
    fill <- is.na(sexo) & !is.na(x)
    sexo[fill] <- as.integer(x[fill] == 6)
  }
  df_unido$sexo <- sexo # 
  
  casado <- rep(NA_integer_, n)
  for (v in intersect(c("p09", "p08"), nms)) {
    x <- como_num(df_unido[[v]])
    if (is.null(x)) next
    fill <- is.na(casado) & !is.na(x)
    casado[fill] <- as.integer(x[fill] %in% c(1, 2))
  }
  df_unido$casado <- casado
  
  est_v <- primer_presente(nms, c("anoest", "anioest", "ed0504"))
  df_unido$anios_est <- if (!is.na(est_v)) como_num(df_unido[[est_v]]) else NA_real_
  
  # --- 3.4b AREA DE RESIDENCIA ---
  area_raw <- rep(NA_real_, n)
  for (v in intersect(c("area_viv", "area"), nms)) {
    x <- como_num(df_unido[[v]])
    if (is.null(x)) next
    fill <- is.na(area_raw) & !is.na(x)
    area_raw[fill] <- x[fill]
  }
  df_unido$rural  <- as.integer(area_raw == 6)
  df_unido$urbano <- as.integer(area_raw == 1)
  df_unido$rural[is.na(area_raw)]  <- NA_integer_
  df_unido$urbano[is.na(area_raw)] <- NA_integer_
  
  # --- 3.5 FACTOR DE EXPANSION ---
  fac_v <- primer_presente(nms, c("fex", "fexajustado", "fex_2025", "fex_2024", "fex_2023", "fex_2022", "factor"))
  df_unido$fex <- if (!is.na(fac_v)) como_num(df_unido[[fac_v]]) else NA_real_
  
  # --- 3.6 ESTADO DE OCUPACION ---
  ocupado <- rep(NA_integer_, n)
  if ("peaa" %in% nms) ocupado <- as.integer(como_num(df_unido$peaa) == 1)
  else if ("pead" %in% nms) ocupado <- as.integer(como_num(df_unido$pead) == 1)
  df_unido$ocupado <- ocupado
  
  # --- 3.7 INFORMALIDAD ---
  cate_v <- primer_presente(nms, c("cate_pea"))
  cate_codes <- if (!is.na(cate_v)) como_num(df_unido[[cate_v]]) else rep(NA_real_, n)
  
  grupo <- rep(NA_character_, n)
  lab_cat <- if (!is.na(cate_v)) attr(df_unido[[cate_v]], "labels") else NULL
  if (!is.null(lab_cat)) {
    labs_norm <- norm_txt(names(lab_cat))
    for (i in seq_along(lab_cat)) {
      g <- dplyr::case_when(
        grepl("empleador|patron|cuenta propia", labs_norm[i]) ~ "indep",
        grepl("famil|no remunerad",           labs_norm[i]) ~ "tfnr",
        grepl("empleado|obrero|domest",       labs_norm[i]) ~ "dep",
        TRUE ~ NA_character_
      )
      if (!is.na(g)) grupo[cate_codes == as.numeric(lab_cat[i])] <- g
    }
  }
  if (all(is.na(grupo)) && !is.na(cate_v)) {
    mx <- suppressWarnings(max(cate_codes, na.rm = TRUE))
    if (is.finite(mx) && mx >= 7) {
      grupo[cate_codes %in% c(1, 2, 3, 4, 8)] <- "dep"
      grupo[cate_codes %in% c(5, 6)]          <- "indep"
      grupo[cate_codes == 7]                  <- "tfnr"
    } else {
      grupo[cate_codes %in% c(1, 2, 6)]       <- "dep"
      grupo[cate_codes %in% c(3, 4)]          <- "indep"
      grupo[cate_codes == 5]                  <- "tfnr"
    }
  }
  
  aporta_v  <- primer_por_etiqueta(df_unido, c("aporta a una caja", "sistema de jubilaci", "asoc.*jubilaci"), prefijo = "b")
  factura_v <- primer_por_etiqueta(df_unido, c("emite factura"), prefijo = "b")
  ruc_v     <- primer_por_etiqueta(df_unido, c("tiene ruc"),    prefijo = "b")
  aporta  <- if (!is.na(aporta_v))  como_num(df_unido[[aporta_v]])  else rep(NA_real_, n)
  factura <- if (!is.na(factura_v)) como_num(df_unido[[factura_v]]) else rep(NA_real_, n)
  ruc     <- if (!is.na(ruc_v))     como_num(df_unido[[ruc_v]])     else rep(NA_real_, n)
  
  factura_ok <- factura
  fill <- is.na(factura_ok) & !is.na(ruc)
  factura_ok[fill] <- ruc[fill]
  
  informalidad <- rep(NA_real_, n)
  es_dep   <- !is.na(grupo) & grupo == "dep"
  es_indep <- !is.na(grupo) & grupo == "indep"
  es_tfnr  <- !is.na(grupo) & grupo == "tfnr"
  
  informalidad[es_dep & aporta == 6] <- 1
  informalidad[es_dep & aporta == 1] <- 2
  informalidad[es_indep & factura_ok == 6] <- 1
  informalidad[es_indep & factura_ok == 1] <- 2
  
  tam_v <- primer_presente(nms, c("tama_pea"))
  if (!is.na(tam_v)) {
    tam <- como_num(df_unido[[tam_v]])
    sin_dato <- es_indep & is.na(informalidad)
    tam_lab <- attr(df_unido[[tam_v]], "labels")
    solo_cod <- varios_cod <- numeric(0)
    if (!is.null(tam_lab)) {
      labs_t <- norm_txt(names(tam_lab))
      solo_cod   <- as.numeric(tam_lab[grepl("\\bsolo\\b", labs_t)])
      varios_cod <- as.numeric(tam_lab[grepl("personas", labs_t)])
    }
    if (length(solo_cod) || length(varios_cod)) {
      informalidad[sin_dato & tam %in% solo_cod]   <- 1
      informalidad[sin_dato & tam %in% varios_cod] <- 2
    } else {
      informalidad[sin_dato & tam == 1]      <- 1
      informalidad[sin_dato & tam %in% 2:9]  <- 2
    }
  }
  informalidad[es_tfnr] <- 1
  if ("rama_agro" %in% names(df_unido)) {
    informalidad[!is.na(df_unido$rama_agro) & df_unido$rama_agro == 1] <- NA
  }
  df_unido$informal <- dplyr::case_when(informalidad == 1 ~ 1L, informalidad == 2 ~ 0L, TRUE ~ NA_integer_)
  
  # --- IMPUTACIÓN LÓGICA DE INFORMALIDAD (Para el sector agropecuario) ---
  # La EPHC no calcula la informalidad para el sector agropecuario (la deja en NA).
  # Siguiendo los criterios de la OIT, imputamos como informales a los:
  # 1. Trabajadores familiares no remunerados (tfnr)
  # 2. Cuenta propia / patrones del sector agropecuario que no emiten factura
  
  df_unido$informal <- dplyr::case_when(
    # 1. Si ya está calculada por el INE, la respetamos
    !is.na(df_unido$informal) ~ df_unido$informal,
    
    # 2. Trabajador familiar no remunerado -> Siempre informal
    grupo == "tfnr" ~ 1L,
    
    # 3. Sector agropecuario (rama 1) y es independiente (cuenta propia/patrón)
    #    pero no emite factura legal -> Informal
    df_unido$rama_agro == 1 & grupo == "indep" & (factura_ok == 6 | is.na(factura_ok)) ~ 1L,
    
    # 4. Cualquier otro caso del agro que quedó en NA (ej. asalariados sin dato)
    #    lo asumimos informal por defecto en el agro
    df_unido$rama_agro == 1 & is.na(df_unido$informal) ~ 1L,
    
    # 5. El resto de los NA (no agro) se quedan como NA
    TRUE ~ NA_integer_
  )
  
  # Guardamos la categoría y el sector para usarlos como controles en los modelos
  df_unido$categoria <- grupo
  df_unido$sector <- rama_chr
  
  # --- 3.8 INGRESOS ---
  comp_candidates <- c("e01aimde", "e01bimde", "e01cimde", "e01dde", "e01ede", "e01fde",
                       "e01gde", "e01hde", "e01ide", "e01jde", "e01kde", "e01lde", "e01mde",
                       "e01kjde", "e02bde", "e02tde", "e02l1bde", "e02l2bde",
                       "ingrevasode", "ingrealmuerzode")
  comp_present <- intersect(comp_candidates, nms)
  ingreso_personal <- rep(NA_real_, n)
  if (length(comp_present)) {
    m_inc <- sapply(df_unido[comp_present], como_num)
    if (is.null(dim(m_inc))) m_inc <- matrix(m_inc, ncol = length(comp_present))
    filas_todas_na <- apply(is.na(m_inc), 1, all)
    ingreso_personal <- rowSums(m_inc, na.rm = TRUE)
    ingreso_personal[filas_todas_na] <- NA_real_
  }
  df_unido$ingreso_personal <- ingreso_personal
  
  hh_key <- primer_presente(nms, c("upm", "ncontrol"))
  ingreso_hogar <- rep(NA_real_, n)
  pers_hogar    <- rep(NA_integer_, n)
  ingreso_pc    <- rep(NA_real_, n)
  if (!is.na(hh_key) && all(c("nvivi", "nhoga") %in% nms)) {
    hh_id <- interaction(df_unido[[hh_key]], df_unido$nvivi, df_unido$nhoga, drop = TRUE)
    ingreso_hogar <- ave(ingreso_personal, hh_id, FUN = function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE))
    pers_hogar <- as.integer(ave(rep(1L, n), hh_id, FUN = length))
    ingreso_pc <- ingreso_hogar / pers_hogar
  }
  df_unido$ingreso_hogar    <- ingreso_hogar
  df_unido$ingreso_hogar_pc <- ingreso_pc
  
  # --- 3.9 SELECCION FINAL Y LOGS ---
  out <- df_unido %>%
    transmute(
      year               = as.integer(anio),
      dist_code2         = dist_code2,
      dept_norm          = dept_norm,
      dept_code          = dept_code,
      rural              = rural,
      urbano             = urbano,
      horas              = horas,
      log_horas          = log_horas,
      agro               = agro,
      informal           = informal,
      categoria          = categoria,
      sector             = sector,
      ingreso_personal   = ingreso_personal,
      ingreso_hogar_pc   = ingreso_hogar_pc,
      log_ingreso        = log1p(ingreso_personal),
      log_ipcm           = log1p(ingreso_hogar_pc),
      edad               = edad,
      sexo               = sexo,
      casado             = casado,
      anios_est          = anios_est,
      fex                = fex,
      ocupado            = ocupado
    ) %>%
    filter(
      ocupado == 1,
      !is.na(edad), edad >= 15, edad <= 65,
      !is.na(horas), horas > 0, horas <= 168,
      !is.na(dept_norm),
      !is.na(fex), fex > 0
    )
  
  out
}

# =============================================================================
# PASO 4: BUCLE MAESTRO
# =============================================================================
CFG <- list(
  list(anio = 1998, per = "eph1997_1998.sav",  viv = "R01_EIH 1997-1998.sav"),
  list(anio = 1999, per = "eph1999.sav",       viv = "R01_EPH1999.sav"),
  list(anio = 2000, per = "eph2000_2001.sav",  viv = "R01_EIH2000-2001.sav"),
  list(anio = 2002, per = "eph2002.sav",       viv = "R01_EPH2002.sav"),
  list(anio = 2003, per = "eph2003.sav",       viv = "R01_EPH2003.sav"),
  list(anio = 2004, per = "eph2004.sav",       viv = "R01_EPH2004.sav"),
  list(anio = 2005, per = "eph2005.sav",       viv = "R01_EPH2005.SAV"),
  list(anio = 2006, per = "eph2006.sav",       viv = "R01_EPH2006.sav"),
  list(anio = 2007, per = "eph2007.sav",       viv = "R01_EPH2007.sav"),
  list(anio = 2008, per = "eph2008.sav",       viv = "R01_EPH2008.SAV"),
  list(anio = 2009, per = "eph2009.sav",       viv = "R01_EPH2009.SAV"),
  list(anio = 2010, per = "eph2010.sav",       viv = "R01_EPH2010.sav"),
  list(anio = 2011, per = "eph2011.sav",       viv = "R01_EPH2011.Sav"),
  list(anio = 2012, per = "eph2012.sav",       viv = "R01_EPH2012.SAV"),
  list(anio = 2013, per = "eph2013.sav",       viv = "R01_EPH2013.SAV"),
  list(anio = 2014, per = "eph2014.sav",       viv = "R01_EPH2014.SAV"),
  list(anio = 2015, per = "eph2015.sav",       viv = "R01_EPH2015.SAV"),
  list(anio = 2016, per = "eph2016.sav",       viv = "R01_EPH2016.sav"),
  list(anio = 2017, per = "eph2017.sav",       viv = "REG01_EPHC2017.SAV"),
  list(anio = 2018, per = "eph2018.sav",       viv = "REG01_EPHC2018.SAV"),
  list(anio = 2019, per = "eph2019.sav",       viv = "REG01_EPHC2019.SAV"),
  list(anio = 2020, per = "eph2020.sav",       viv = "REG01_EPHC2020.SAV"),
  list(anio = 2021, per = "eph2021.sav",       viv = "REG01_EPHC2021.SAV"),
  list(anio = 2022, per = "eph2022.SAV",       viv = "REG01_EPHC_ANUAL_2022.SAV"),
  list(anio = 2023, per = "ephc_2023.SAV",     viv = "REG01_EPHC_ANUAL_2023.SAV"),
  list(anio = 2024, per = "ephc_2024.SAV",     viv = "REG01_EPHC_ANUAL_2024.SAV"),
  list(anio = 2025, per = "ephc_2025.SAV",     viv = "REG01_EPHC_ANUAL_2025.SAV")
)

construir_panel <- function(cfg = CFG, ruta = proj_dir, solo_anios = NULL) {
  if (!is.null(solo_anios)) cfg <- Filter(function(x) x$anio %in% solo_anios, cfg)
  resultados <- vector("list", length(cfg))
  for (i in seq_along(cfg)) {
    cc <- cfg[[i]]
    message("\n--- Procesando anio ", cc$anio, " (", cc$per, ") ---")
    res <- tryCatch({
      df <- unir_bases_anio(cc$per, cc$viv, ruta = ruta, verbose = TRUE)
      proc <- procesar_ephc_anio(cc$anio, df)
      message("   observaciones finales: ", nrow(proc))
      proc
    }, error = function(e) {
      message("   [ERROR] anio ", cc$anio, ": ", conditionMessage(e))
      NULL
    })
    resultados[[i]] <- res
  }
  dplyr::bind_rows(resultados)
}

# =============================================================================
# EJECUCION
# =============================================================================
# BUCLE COMPLETO
message("\n>>> CONSTRUYENDO PANEL COMPLETO")
base_panel_completa <- construir_panel()

# GUARDAR
utils::write.csv(base_panel_completa, file.path(proj_dir, "BASE_EPH.csv"), row.names = FALSE)
message(">> Guardado exitosamente")

# =============================================================================
# MERGE CON DATOS DE LLUVIA
# =============================================================================

rm(list = ls())

# ============================================================
# 0. INSTALAR PAQUETES
# ============================================================

packages <- c("tidyverse","haven")

for (pkg in packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
  library(pkg, character.only = TRUE)
}

# ============================================================
# 1. DATOS DE LLUVIA
# ============================================================

# 1.1. Cargar base de datos de formato .csv


data_lluvia <- read_csv("paraguay_rainfall_panel_district_updated.csv")

# 1.2. Restringir base de datos a periodo 2002-2025

data_lluvia_0225 <- data_lluvia %>% filter(between(year, 2002, 2025))

# 1.3. Comprobar que todos los distritos tienen valores de SPI3 los 12 meses de todos los años (opcional)

data_lluvia_0225 %>%
  group_by(dist_code2, year) %>%
  summarise(n_meses = n_distinct(month), n_spi3 = sum(!is.na(SPI3)), .groups = "drop") %>%
  filter(n_meses != 12 | n_spi3 != 12)

# A tibble: 0 × 4
# ℹ 4 variables: dist_code2 <dbl>, year <dbl>, n_meses <int>, n_spi3 <int>

# 1.4. Convertir los valores mensuales de SPI3 a valores anuales

data_spi3_anual_0225 <- data_lluvia_0225 %>%
  group_by(dept_code, dept_code2, dist_code, dist_code2, year) %>%
  summarise(SPI3_anual = mean(SPI3), .groups = "drop")

# 1.5. Comprobar que haya una solo observación por distrito-año (opcional)

data_spi3_anual_0225 %>%
  count(dist_code2, year) %>%
  filter(n != 1)

# A tibble: 0 × 3
# ℹ 3 variables: dist_code2 <dbl>, year <dbl>, n <int>

# 1.6. Crear una base anual a nivel departamental 
# (En caso de que no consigamos la variable identificadora de distritos de la EPHC)

data_spi3_depto_0225 <- data_spi3_anual_0225 %>%
  group_by(dept_code, dept_code2, year) %>%
  summarise(SPI3_anual_depto = mean(SPI3_anual), .groups = "drop")

# 1.7. Comprobar que haya una solo observación por departamento-año (opcional)

data_spi3_depto_0225 %>%
  count(dept_code2, year) %>%
  filter(n != 1)

# A tibble: 0 × 3
# ℹ 3 variables: dept_code2 <dbl>, year <dbl>, n <int>

# ============================================================
# 2. DATOS DE EPHC
# ============================================================

# 2.1. Cargar bases de datos de formato .sav

eph <- read_csv("BASE_EPH.csv")


# ============================================================
# 3. JUNTANDO LAS BASES DE DATOS DE LLUVIA Y EPHC
# ============================================================

# 3.1. Caso 1: Tenemos la variable identificadora de distrito de la EPHC 
# NECESITAMOS QUE EL NOMBRE DE LA VARIABLE IDENTIFICADORA DE DISTRITO SEA LA MISMA EN TODAS LAS BASES DE DATOS
# La llamamos dist_code2 en todas las bases

#data_final <- eph %>%
# left_join(data_spi3_anual_0225,
#  by = c("dist_code2", "year"))

#write.csv(data_final, "BASE_TESIS.csv") 80% DATOS PERDIDOS POR DIFERENCIAS EN LA CODIFICACION DE DIST_CODE2


# ------------------------------------------------------------------------------------------------------------ #

# 1. Asegurar que ambos sean numéricos
data_final <- eph %>%
  mutate(dept_code = as.numeric(dept_code)) %>%
  left_join(
    data_spi3_depto_0225 %>% mutate(dept_code = as.numeric(dept_code)),
    by = c("dept_code", "year")
  )

# 2. Verificar la pérdida de datos
sum(is.na(data_final$SPI3_anual_depto)) / nrow(data_final) * 100

library(dplyr)
library(stringr)

# 1. Crear la base de lluvia a nivel departamento con el nombre normalizado
data_lluvia_depto <- data_lluvia_0225 %>%
  mutate(
    # Limpiamos el nombre: minúsculas, sin tildes, espacios por guiones bajos
    dept_norm = dept_name %>%
      tolower() %>%
      iconv(from = "", to = "ASCII//TRANSLIT") %>%
      str_replace_all("[^a-z0-9]+", "_") %>%
      str_replace_all("^_+|_+$", "")
  ) %>%
  group_by(dept_norm, year) %>%
  summarise(
    SPI3_anual_depto = mean(SPI3, na.rm = TRUE), 
    .groups = "drop"
  )


# 2. Unir la EPHC con la lluvia usando el nombre del departamento


data_final <- eph %>%
  left_join(
    data_lluvia_depto,
    by = c("dept_norm", "year")
  )

# 3. Verificar cuántos datos se perdieron
cat("Porcentaje de NA en SPI3:", sum(is.na(data_final$SPI3_anual_depto)) / nrow(data_final) * 100, "%\n")

# 4. Filtrar años sin datos de SPI3 y seleccionar solo las columnas que realmente vas a usar para los modelos
data_modelos <-  data_final %>%
  filter(year >= 2002) %>%     
  select(
    year, dept_code, dept_norm, dist_code2,
    horas, log_horas,
    SPI3_anual_depto,
    agro, informal, categoria, sector,
    ingreso_personal, ingreso_hogar_pc, log_ingreso, log_ipcm,
    edad, sexo, casado, anios_est,
    rural, urbano, ocupado,
    fex
  )                     

cat("Observaciones tras filtro:", nrow(data_final), "\n")
cat("NA en SPI3:", round(mean(is.na(data_final$SPI3_anual_depto)) * 100, 1), "%\n")


# Guardar la base final
write.csv(data_modelos, "BASE_TESIS.csv", row.names = FALSE)


# =============================================================================
# MODELOS
# =============================================================================

library(fixest)
library(modelsummary)
library(readr)
library(dplyr)

data <- read_csv("BASE_TESIS.csv") %>%
  mutate(
    # Variables auxiliares para interacciones y controles
    edad2          = edad^2,
    sequia_extrema = ifelse(SPI3_anual_depto < -1.0, 1, 0),
    sequia_leve    = ifelse(SPI3_anual_depto < -0.5, 1, 0),
    sequia_severa  = ifelse(SPI3_anual_depto < -1.5, 1, 0)
  )

# -----------------------------------------------------------------------------
# Controles comunes
# -----------------------------------------------------------------------------
controles <- "edad + edad2 + sexo + casado + anios_est"

# =============================================================================
# 1. MODELOS GENERALES (horas trabajadas)
# =============================================================================

# M1: FE Año
m1 <- feols(
  as.formula(paste("log_horas ~ SPI3_anual_depto * agro +", controles, "| year")),
  data = data, weights = ~fex, cluster = ~dept_code
)

# M2: FE Depto + Año (principal)
m2 <- feols(
  as.formula(paste("log_horas ~ SPI3_anual_depto * agro +", controles, "| dept_code + year")),
  data = data, weights = ~fex, cluster = ~dept_code
)

# M3: FE Depto + Año + control por informalidad
m3 <- feols(
  as.formula(paste("log_horas ~ SPI3_anual_depto * agro + informal +", controles, "| dept_code + year")),
  data = data, weights = ~fex, cluster = ~dept_code
)

# M4: FE Depto + Año + informalidad + rural
m4 <- feols(
  as.formula(paste("log_horas ~ SPI3_anual_depto * agro + informal + rural +", controles, "| dept_code + year")),
  data = data, weights = ~fex, cluster = ~dept_code
)

# M5: Triple interacción con informalidad (¿la sequía afecta distinto a informales?)
m5 <- feols(
  as.formula(paste("log_horas ~ SPI3_anual_depto * agro * informal +", controles, "| dept_code + year")),
  data = data, weights = ~fex, cluster = ~dept_code
)

modelsummary(
  list("FE Año"             = m1,
       "FE Depto+Año"       = m2,
       "+ Informal"         = m3,
       "+ Informal + Rural" = m4,
       "Triple interacción" = m5),
  stars    = TRUE,
  gof_omit = "AIC|BIC|Log.Lik|RMSE"
)

# =============================================================================
# 2. MODELO AGROPECUARIO (solo agro == 1)
# =============================================================================

data_agro <- data %>% filter(agro == 1)

m_agro_niveles <- feols(
  as.formula(paste("horas ~ SPI3_anual_depto + informal +", controles, "| dept_code + year")),
  data = data_agro, weights = ~fex, cluster = ~dept_code
)

m_agro_log <- feols(
  as.formula(paste("log_horas ~ SPI3_anual_depto + informal +", controles, "| dept_code + year")),
  data = data_agro, weights = ~fex, cluster = ~dept_code
)

modelsummary(
  list("Horas (niveles)" = m_agro_niveles,
       "log(Horas)"      = m_agro_log),
  stars    = TRUE,
  gof_omit = "AIC|BIC|Log.Lik|RMSE"
)

# =============================================================================
# 3. MODELO SEQUÍA EXTREMA (dummy)
# =============================================================================

m_sequia <- feols(
  as.formula(paste("log_horas ~ sequia_extrema * agro + informal +", controles, "| dept_code + year")),
  data = data, weights = ~fex, cluster = ~dept_code
)

summary(m_sequia)

# =============================================================================
# 4. CHEQUEO DE ROBUSTEZ: umbrales de sequía
# =============================================================================

m_leve <- feols(
  as.formula(paste("log_horas ~ sequia_leve * agro + informal +", controles, "| dept_code + year")),
  data = data, weights = ~fex, cluster = ~dept_code
)

m_severa <- feols(
  as.formula(paste("log_horas ~ sequia_severa * agro + informal +", controles, "| dept_code + year")),
  data = data, weights = ~fex, cluster = ~dept_code
)

modelsummary(
  list("Leve (-0.5)"   = m_leve,
       "Extrema (-1.0)"= m_sequia,
       "Severa (-1.5)" = m_severa),
  stars    = TRUE,
  gof_omit = "AIC|BIC|Log.Lik|RMSE"
)

# =============================================================================
# 5. MODELOS DE INGRESO (nuevos, usando ingreso_personal / ingreso_hogar_pc)
# =============================================================================

# 5.1 Ingreso personal (solo ocupados con ingreso > 0)
data_ing <- data %>%
  filter(!is.na(log_ingreso), ingreso_personal > 0)

m_ing1 <- feols(
  as.formula(paste("log_ingreso ~ SPI3_anual_depto * agro + informal +", controles, "| dept_code + year")),
  data = data_ing, weights = ~fex, cluster = ~dept_code
)

# 5.2 Ingreso per cápita del hogar
data_ipc <- data %>%
  filter(!is.na(log_ipcm), ingreso_hogar_pc > 0)

m_ing2 <- feols(
  as.formula(paste("log_ipcm ~ SPI3_anual_depto * agro + informal +", controles, "| dept_code + year")),
  data = data_ipc, weights = ~fex, cluster = ~dept_code
)

# 5.3 Ingreso personal: triple interacción con informalidad
m_ing3 <- feols(
  as.formula(paste("log_ingreso ~ SPI3_anual_depto * agro * informal +", controles, "| dept_code + year")),
  data = data_ing, weights = ~fex, cluster = ~dept_code
)

# 5.4 Ingreso: sequía extrema (dummy)
m_ing4 <- feols(
  as.formula(paste("log_ingreso ~ sequia_extrema * agro + informal +", controles, "| dept_code + year")),
  data = data_ing, weights = ~fex, cluster = ~dept_code
)

modelsummary(
  list("log Ingreso personal"   = m_ing1,
       "log Ingreso pc hogar"   = m_ing2,
       "Triple interacción"     = m_ing3,
       "Sequía extrema (dummy)" = m_ing4),
  stars    = TRUE,
  gof_omit = "AIC|BIC|Log.Lik|RMSE"
)

# =============================================================================
# 6. TABLA RESUMEN FINAL 
# =============================================================================

modelsummary(
  list("Horas: FE Año"        = m1,
       "Horas: FE Depto+Año"  = m2,
       "Horas: + Informal"    = m3,
       "Ingreso personal"     = m_ing1,
       "Ingreso pc hogar"     = m_ing2,
       "Sequía extrema"       = m_sequia),
  stars    = TRUE,
  gof_omit = "AIC|BIC|Log.Lik|RMSE",
  output   = "tabla_modelos.docx"
)

