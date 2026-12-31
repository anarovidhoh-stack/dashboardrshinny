library(shiny)
library(bslib)
library(readxl)
library(dplyr)
library(tidyr)
library(leaflet)
library(sf)
library(plotly)
library(jsonlite)

DATA_PATH <- "data/data_jateng_ori.xlsx"
GEOJSON_PATH <- "data/38 Provinsi Indonesia - Kabupaten (1).json"

local_renv <- file.path(dirname(DATA_PATH), "Magang PMK", ".Renviron")
if (file.exists(local_renv)) {
  readRenviron(local_renv)
}

parse_num_id <- function(x) {
  s <- as.character(x)
  s <- gsub("\u00A0", " ", s, fixed = TRUE)
  s <- trimws(gsub("['\"]", "", s))
  s[s %in% c("", "-", "--", "NA", "N/A", "null", "NULL")] <- NA_character_
  s <- gsub("%", "", s, fixed = TRUE)
  s <- gsub("\\s+", "", s)
  both <- !is.na(s) & grepl("\\.", s) & grepl(",", s)
  s[both] <- gsub("\\.", "", s[both])
  s[both] <- gsub(",", ".", s[both])
  only_comma <- !is.na(s) & grepl(",", s) & !grepl("\\.", s)
  s[only_comma] <- gsub(",", ".", s[only_comma])
  suppressWarnings(as.numeric(s))
}

normalize_kode4 <- function(x) {
  digits <- gsub("[^0-9]", "", as.character(x))
  digits <- substr(digits, 1, 4)
  out <- suppressWarnings(as.integer(digits))
  ifelse(is.na(out), NA_character_, sprintf("%04d", out))
}

normalize_nama_wilayah <- function(x) {
  s <- gsub("\u00A0", " ", as.character(x), fixed = TRUE)
  s <- toupper(gsub("\\s+", " ", trimws(s)))
  s <- gsub("^KAB\\.\\s*", "KABUPATEN ", s)
  s <- gsub("^KAB\\s+", "KABUPATEN ", s)
  s
}

CORE_VARS <- c(
  "Rata-rata Lama Sekolah" = "rls_2026",
  "Partisipasi Sekolah Remaja" = "aps_16_18_2023",
  "Umur Harapan Hidup" = "uhh_2026",
  "Prevalensi Stunting" = "stunting_prevalensi_stunting",
  "Imunisasi Bayi Lengkap" = "imunisasi_persentase_imunisasi_bayi_lengkap"
)

PILLAR_VARS <- list(
  "Pendidikan" = c("rls_2026", "aps_16_18_2023"),
  "Kesehatan" = c("uhh_2026", "stunting_prevalensi_stunting", "imunisasi_persentase_imunisasi_bayi_lengkap"),
  "Gabungan" = unname(CORE_VARS)
)

VAR_LABELS <- setNames(names(CORE_VARS), unname(CORE_VARS))

raw_df <- read_excel(DATA_PATH, sheet = 1, col_types = "text") %>%
  as.data.frame(stringsAsFactors = FALSE)

names(raw_df) <- trimws(names(raw_df))

num_cols <- setdiff(names(raw_df), c("kode_wilayah", "nama_wilayah"))
for (col in num_cols) {
  raw_df[[col]] <- parse_num_id(raw_df[[col]])
}

sum_cols <- function(df, cols) {
  existing <- intersect(cols, names(df))
  if (length(existing) == 0) return(rep(0, nrow(df)))
  rowSums(df[, existing, drop = FALSE], na.rm = TRUE)
}

negeri_siswa_cols <- grep("_negeri_siswa$", names(raw_df), value = TRUE)
swasta_siswa_cols <- grep("_swasta_siswa$", names(raw_df), value = TRUE)
satpen_cols <- grep("_sekolah$", names(raw_df), value = TRUE)

df_jateng <- raw_df %>%
  mutate(
    kode_wilayah = normalize_kode4(kode_wilayah),
    nama_wilayah = trimws(as.character(nama_wilayah)),
    key_nama = normalize_nama_wilayah(nama_wilayah),
    siswa_negeri_total = sum_cols(., negeri_siswa_cols),
    siswa_swasta_total = sum_cols(., swasta_siswa_cols),
    satuan_pendidikan_total = sum_cols(., satpen_cols),
    tbc_estimasi = tbc_estimasi_kasus_107_488_kasus,
    tbc_temuan = tbc_jumlah_penemuan_kasus_89_967_kasus
  )

sf::sf_use_s2(FALSE)
shp_raw <- st_read(GEOJSON_PATH, quiet = TRUE) %>%
  st_transform(4326) %>%
  st_make_valid()

shp_indonesia <- shp_raw %>%
  st_simplify(preserveTopology = TRUE, dTolerance = 0.01)

IDN_BBOX <- as.list(st_bbox(shp_indonesia))

non_geom_cols <- setdiff(names(shp_raw), attr(shp_raw, "sf_column"))

pick_best_col <- function(sf_obj, cols, matcher_fn, targets) {
  best_col <- NULL
  best_hits <- 0L
  for (col in cols) {
    vals <- matcher_fn(sf_obj[[col]])
    hits <- sum(!is.na(vals) & vals %in% targets)
    if (hits > best_hits) {
      best_hits <- hits
      best_col <- col
    }
  }
  list(col = best_col, hits = best_hits)
}

code_match <- pick_best_col(shp_raw, non_geom_cols, normalize_kode4, df_jateng$kode_wilayah)
name_match <- pick_best_col(shp_raw, non_geom_cols, normalize_nama_wilayah, df_jateng$key_nama)

if (!is.null(code_match$col) && code_match$hits >= 30L) {
  shp_jateng <- shp_raw %>%
    mutate(kode_wilayah = normalize_kode4(.data[[code_match$col]])) %>%
    filter(kode_wilayah %in% df_jateng$kode_wilayah) %>%
    left_join(df_jateng, by = "kode_wilayah")
} else if (!is.null(name_match$col) && name_match$hits >= 25L) {
  shp_jateng <- shp_raw %>%
    mutate(key_nama = normalize_nama_wilayah(.data[[name_match$col]])) %>%
    filter(key_nama %in% df_jateng$key_nama) %>%
    left_join(df_jateng, by = "key_nama")
} else {
  strip_kab <- function(x) {
    s <- normalize_nama_wilayah(x)
    gsub("^KABUPATEN\\s+", "", s)
  }
  df_alt <- df_jateng %>% mutate(key_alt = strip_kab(nama_wilayah))
  alt_match <- pick_best_col(shp_raw, non_geom_cols, strip_kab, df_alt$key_alt)
  if (is.null(alt_match$col) || alt_match$hits == 0L) {
    stop("Tidak menemukan kolom kode atau nama kabupaten dan kota Jawa Tengah di file JSON.")
  }
  prov_cols <- grep("prov|wadmpr|nm_prov", non_geom_cols, ignore.case = TRUE, value = TRUE)
  shp_sub <- shp_raw
  if (length(prov_cols) > 0) {
    is_jt <- grepl("JAWA TENGAH|JATENG", toupper(as.character(shp_sub[[prov_cols[1]]])))
    if (any(is_jt, na.rm = TRUE)) shp_sub <- shp_sub[which(is_jt), ]
  }
  shp_jateng <- shp_sub %>%
    mutate(key_alt = strip_kab(.data[[alt_match$col]])) %>%
    filter(key_alt %in% df_alt$key_alt) %>%
    left_join(df_alt, by = "key_alt") %>%
    select(-key_alt)
}

shp_jateng <- shp_jateng %>%
  group_by(kode_wilayah) %>%
  summarise(across(everything(), ~ dplyr::first(.x)), do_union = TRUE, .groups = "drop") %>%
  st_as_sf()

JATENG_BBOX <- as.list(st_bbox(shp_jateng))

missing_stunting_names <- df_jateng$nama_wilayah[is.na(df_jateng$stunting_prevalensi_stunting)]

prov_stats <- list(
  rls = mean(df_jateng$rls_2026, na.rm = TRUE),
  aps_remaja = mean(df_jateng$aps_16_18_2023, na.rm = TRUE),
  satpen_total = sum(df_jateng$satuan_pendidikan_total, na.rm = TRUE),
  uhh = mean(df_jateng$uhh_2026, na.rm = TRUE),
  stunting = mean(df_jateng$stunting_prevalensi_stunting, na.rm = TRUE),
  imunisasi = mean(df_jateng$imunisasi_persentase_imunisasi_bayi_lengkap, na.rm = TRUE),
  tbc_estimasi_total = sum(df_jateng$tbc_estimasi, na.rm = TRUE),
  tbc_temuan_total = sum(df_jateng$tbc_temuan, na.rm = TRUE)
)

fmt_id <- function(x, digits = 2) {
  if (is.null(x) || length(x) == 0) return(character(0))
  vapply(x, function(val) {
    if (is.na(val)) return("Belum tersedia")
    formatC(round(as.numeric(val), digits), format = "f", digits = digits, big.mark = ".", decimal.mark = ",")
  }, character(1))
}

fmt_int <- function(x) {
  if (is.null(x) || length(x) == 0) return(character(0))
  vapply(x, function(val) {
    if (is.na(val)) return("Belum tersedia")
    formatC(round(as.numeric(val)), format = "f", digits = 0, big.mark = ".", decimal.mark = ",")
  }, character(1))
}

fmt_p <- function(p) {
  if (is.na(p)) return("tidak dapat dihitung")
  if (p < 0.001) return("p < 0,001")
  paste0("p = ", formatC(round(p, 3), format = "f", digits = 3, decimal.mark = ","))
}

clean_ai_text <- function(txt) {
  txt <- gsub("_", " ", txt, fixed = TRUE)
  txt <- gsub(":", "", txt, fixed = TRUE)
  txt <- gsub("bukan kebetulan", "cukup konsisten antarwilayah", txt, ignore.case = TRUE)
  txt <- gsub("arah berlawanan arah", "berlawanan arah", txt, ignore.case = TRUE)
  txt <- gsub("Fokuskan[^.]*\\.\\s*", "", txt, ignore.case = TRUE)
  lines <- trimws(strsplit(txt, "\n", fixed = TRUE)[[1]])
  lines <- lines[nzchar(lines)]
  paste(lines, collapse = "\n")
}

compute_clusters <- function(df, vars, k = 3) {
  vars <- intersect(vars, names(df))
  label_kosong <- if ("stunting_prevalensi_stunting" %in% vars) {
    "Data stunting kosong"
  } else {
    "Data indikator belum lengkap"
  }
  out <- tibble(
    kode_wilayah = df$kode_wilayah,
    kelompok = rep(label_kosong, nrow(df))
  )
  if (length(vars) < 1) {
    out$kelompok <- "Pilih minimal 1 indikator"
    return(out)
  }
  
  complete_idx <- stats::complete.cases(df[, vars, drop = FALSE])
  if (sum(complete_idx) < k + 1) {
    out$kelompok[complete_idx] <- "Kelompok utama"
    return(out)
  }
  
  mat <- scale(as.matrix(df[complete_idx, vars, drop = FALSE]))
  set.seed(42)
  km <- stats::kmeans(mat, centers = k, nstart = 25)
  
  signed_mat <- mat
  if ("stunting_prevalensi_stunting" %in% colnames(signed_mat)) {
    signed_mat[, "stunting_prevalensi_stunting"] <- -signed_mat[, "stunting_prevalensi_stunting"]
  }
  cluster_score <- tapply(rowMeans(signed_mat), km$cluster, mean)
  ordered_ids <- names(sort(cluster_score, decreasing = TRUE))
  label_map <- setNames(
    c("Capaian tinggi", "Menengah", "Prioritas gabungan")[seq_along(ordered_ids)],
    ordered_ids
  )
  
  out$kelompok[complete_idx] <- unname(label_map[as.character(km$cluster)])
  out
}

compute_spearman_pairs <- function(df, vars) {
  vars <- intersect(vars, names(df))
  if (length(vars) < 2) {
    return(tibble(
      pasangan = character(),
      var_x = character(),
      var_y = character(),
      rho = numeric(),
      p_val = numeric()
    ))
  }
  
  combos <- utils::combn(vars, 2, simplify = FALSE)
  rows <- lapply(combos, function(pair) {
    sub <- df[, pair, drop = FALSE]
    sub <- sub[stats::complete.cases(sub), , drop = FALSE]
    if (nrow(sub) < 3) {
      return(tibble(
        pasangan = paste(VAR_LABELS[[pair[1]]], "dan", VAR_LABELS[[pair[2]]]),
        var_x = pair[1],
        var_y = pair[2],
        rho = NA_real_,
        p_val = NA_real_
      ))
    }
    ct <- suppressWarnings(stats::cor.test(sub[[1]], sub[[2]], method = "spearman", exact = FALSE))
    tibble(
      pasangan = paste(VAR_LABELS[[pair[1]]], "dan", VAR_LABELS[[pair[2]]]),
      var_x = pair[1],
      var_y = pair[2],
      rho = unname(as.numeric(ct$estimate)),
      p_val = as.numeric(ct$p.value)
    )
  })
  
  bind_rows(rows) %>% arrange(desc(abs(rho)))
}

AI_CACHE_FILE <- file.path(dirname(DATA_PATH), "ai_cache_jateng.rds")
ai_cache <- new.env(parent = emptyenv())

if (file.exists(AI_CACHE_FILE)) {
  tersimpan <- tryCatch(readRDS(AI_CACHE_FILE), error = function(e) list())
  for (k in names(tersimpan)) {
    assign(k, tersimpan[[k]], envir = ai_cache)
  }
}

simpan_ai_cache <- function() {
  tryCatch(saveRDS(as.list(ai_cache), AI_CACHE_FILE), error = function(e) NULL)
}


pilih_metode_statistik <- function(vars) {
  n_v <- length(vars)
  if (n_v <= 1) {
    list(
      kode = "persentil_zscore",
      label = "Peringkat persentil dan penyamaan skala z-score",
      alasan = "Hanya satu indikator yang aktif sehingga posisi wilayah dibandingkan langsung terhadap sebaran 35 daerah."
    )
  } else if (n_v == 2) {
    list(
      kode = "spearman_kuadran",
      label = "Korelasi peringkat Spearman dan kuadran median",
      alasan = "Dua indikator aktif paling jelas dibaca arah hubungannya sekaligus posisi kuadran tinggi atau rendah."
    )
  } else {
    list(
      kode = "kmeans_spearman",
      label = "K-Means 3 kelompok setelah penyamaan skala dan korelasi peringkat Spearman",
      alasan = "Tiga atau lebih indikator aktif diringkas menjadi 3 kelompok sambil memetakan pasangan hubungan terkuat."
    )
  }
}

generate_auto_ai_summary <- function(row_df, cluster_label, pair_df, active_vars = unname(CORE_VARS)) {
  api_key <- trimws(Sys.getenv("GEMINI_API_KEY", ""))
  if (!nzchar(api_key)) {
    return("GEMINI_API_KEY belum terbaca. Isi file .Renviron di folder proyek lalu restart sesi R.")
  }
  if (!requireNamespace("curl", quietly = TRUE)) {
    return("Paket curl belum terpasang. Jalankan install.packages('curl') di Console.")
  }

  vars <- intersect(active_vars, names(VAR_LABELS))
  if (length(vars) == 0) vars <- unname(CORE_VARS)
  metode_info <- pilih_metode_statistik(vars)

  pair_sig <- if (nrow(pair_df) > 0) paste(pair_df$pasangan, collapse = "|") else "none"
  cache_key <- paste(row_df$kode_wilayah[1], cluster_label, metode_info$kode, paste(vars, collapse = ","), pair_sig, "v3", sep = "||")

  if (exists(cache_key, envir = ai_cache, inherits = FALSE)) {
    return(get(cache_key, envir = ai_cache, inherits = FALSE))
  }

  top_pair <- if (nrow(pair_df) > 0) {
    list(
      pasangan = pair_df$pasangan[1],
      rho = fmt_id(pair_df$rho[1], 3),
      p_value = fmt_p(pair_df$p_val[1])
    )
  } else {
    NULL
  }

  payload <- list(
    wilayah = row_df$nama_wilayah[1],
    kelompok = cluster_label,
    metode_dipilih = metode_info$label,
    alasan_metode = metode_info$alasan,
    indikator_aktif = unname(VAR_LABELS[vars]),
    indikator_wilayah = list(
      lama_sekolah_2026 = row_df$rls_2026[1],
      partisipasi_remaja_2023 = row_df$aps_16_18_2023[1],
      umur_harapan_hidup_2026 = row_df$uhh_2026[1],
      stunting_2025 = row_df$stunting_prevalensi_stunting[1],
      imunisasi_2025 = row_df$imunisasi_persentase_imunisasi_bayi_lengkap[1]
    ),
    rata_rata_jateng = list(
      lama_sekolah_2026 = prov_stats$rls,
      partisipasi_remaja_2023 = prov_stats$aps_remaja,
      umur_harapan_hidup_2026 = prov_stats$uhh,
      stunting_2025 = prov_stats$stunting,
      imunisasi_2025 = prov_stats$imunisasi
    ),
    hubungan_terkuat = top_pair,
    tahun_sumber = c(2023, 2025, 2026)
  )

  prompt_text <- paste(
    "Tulis ringkasan padat (maksimal 3 baris) dalam bahasa Indonesia mengalir dari JSON berikut.",
    "Baris 1 judul singkat berisi nama wilayah, kelompoknya, metode_dipilih, serta alasan singkat dari alasan_metode.",
    "Baris 2 diawali '• ' bahas hanya indikator di indikator_aktif beserta perbandingannya terhadap rata-rata Jateng.",
    "Baris 3 diawali '• ' jika hubungan_terkuat tidak null, sebut pasangan, rho, dan p_value persis dari JSON lalu jelaskan alasan nyata mengapa keduanya berjalan seiring atau tidak seiring dari sisi kualitas SDM, literasi kesehatan keluarga, pekerjaan dan pendapatan rumah tangga, serta letak geografis dan akses layanan (gunakan bahasa hubungan, bukan klaim sebab-akibat tunggal).",
    "Dilarang menulis frasa bukan kebetulan, kalimat saran atau fokuskan, tanda titik dua, garis bawah, maupun istilah statistik selain rho dan p-value.",
    jsonlite::toJSON(payload, auto_unbox = TRUE, na = "null")
  )

  body_json <- jsonlite::toJSON(
    list(
      contents = list(
        list(parts = list(list(text = prompt_text)))
      ),
      generationConfig = list(temperature = 0.35, maxOutputTokens = 480)
    ),
    auto_unbox = TRUE
  )

  endpoint <- paste0(
    "https://",
    "generativelanguage",
    ".googleapis.com",
    "/v1beta/models/gemini-3.5-flash-lite:generateContent"
  )

  tryCatch({
    h <- curl::new_handle()
    curl::handle_setheaders(
      h,
      "Content-Type" = "application/json",
      "x-goog-api-key" = api_key
    )
    curl::handle_setopt(h, postfields = body_json, timeout = 25)
    resp <- curl::curl_fetch_memory(endpoint, handle = h)
    isi <- rawToChar(resp$content)
    if (resp$status_code != 200) {
      return(paste0("Status HTTP ", resp$status_code, " — ", substr(isi, 1, 450)))
    }
    parsed <- jsonlite::fromJSON(isi, simplifyVector = FALSE)
    parts <- parsed$candidates[[1]]$content$parts
    teks_vec <- unlist(lapply(parts, function(p) {
      if (isTRUE(p$thought) || is.null(p$text)) return(NULL)
      as.character(p$text)
    }))
    txt <- trimws(paste(teks_vec, collapse = "\n"))
    if (!nzchar(txt)) {
      return(paste0("Balasan kosong dari server — ", substr(isi, 1, 400)))
    }
    hasil <- clean_ai_text(txt)
    assign(cache_key, hasil, envir = ai_cache)
    simpan_ai_cache()
    hasil
  }, error = function(e) {
    paste0("Gagal menghubungi server Gemini. ", conditionMessage(e))
  })
}

css_modern <- tags$style(HTML("
  body {
    background-color: #f3f5f9;
    font-family: 'Inter', 'Plus Jakarta Sans', 'Segoe UI', system-ui, sans-serif;
    color: #0f172a;
    padding-bottom: 24px;
  }
  .container-fluid {
    max-width: 1420px;
    padding: 0 20px;
  }
  .app-header {
    background: #ffffff;
    border: 1px solid #e5e9f2;
    border-radius: 16px;
    padding: 14px 22px;
    margin: 14px 0;
    display: flex;
    justify-content: space-between;
    align-items: center;
    flex-wrap: wrap;
    gap: 12px;
    box-shadow: 0 6px 20px rgba(15, 23, 42, 0.04);
  }
  .brand-wrap {
    display: flex;
    align-items: center;
    gap: 13px;
  }
  .brand-mark {
    width: 38px;
    height: 38px;
    border-radius: 11px;
    background: linear-gradient(135deg, #2c2a7c 0%, #4f63d2 100%);
    color: #ffffff;
    font-weight: 800;
    font-size: 14px;
    display: flex;
    align-items: center;
    justify-content: center;
    box-shadow: 0 4px 10px rgba(44, 42, 124, 0.25);
  }
  .app-header h2 {
    margin: 0;
    font-size: 18px;
    font-weight: 800;
    letter-spacing: -0.02em;
    color: #0f172a;
  }
  .app-header p {
    margin: 2px 0 0 0;
    font-size: 12px;
    color: #64748b;
  }
  .soft-card {
    background: #ffffff;
    border: 1px solid #e5e9f2;
    border-radius: 16px;
    padding: 16px 18px;
    margin-bottom: 14px;
    box-shadow: 0 4px 14px rgba(15, 23, 42, 0.03);
    overflow-x: auto;
  }
  .kpi-card {
    padding: 15px 18px;
    position: relative;
    overflow: hidden;
  }
  .kpi-card::before {
    content: '';
    position: absolute;
    left: 0;
    top: 14px;
    bottom: 14px;
    width: 4px;
    border-radius: 0 4px 4px 0;
    background: #2c2a7c;
  }
  .kpi-label {
    font-size: 11px;
    font-weight: 700;
    text-transform: uppercase;
    letter-spacing: 0.05em;
    color: #64748b;
    padding-left: 6px;
  }
  .kpi-value {
    font-size: 24px;
    font-weight: 800;
    letter-spacing: -0.02em;
    color: #0f172a;
    margin-top: 5px;
    padding-left: 6px;
    line-height: 1.15;
  }
  .kpi-sub {
    font-size: 11.5px;
    color: #64748b;
    margin-top: 4px;
    padding-left: 6px;
  }
  .card-heading {
    font-size: 13px;
    font-weight: 700;
    color: #0f172a;
    margin-bottom: 10px;
  }
  .ai-card {
    background: linear-gradient(180deg, #ffffff 0%, #f8faff 100%);
    border: 1px solid #dbe4ff;
    border-radius: 16px;
    padding: 18px 20px;
    box-shadow: 0 6px 18px rgba(44, 42, 124, 0.05);
  }
  .ai-pill {
    display: inline-block;
    background: #eef2ff;
    color: #2c2a7c;
    font-size: 11px;
    font-weight: 700;
    padding: 4px 12px;
    border-radius: 999px;
    margin-bottom: 8px;
  }
  .ai-body {
    display: flex;
    flex-direction: column;
    gap: 6px;
    font-size: 13px;
    line-height: 1.55;
    color: #1e293b;
    margin: 0;
  }
  .ai-body p {
    margin: 0;
  }
  .nav-tabs {
    border-bottom: none;
    background: #e9edf5;
    padding: 4px;
    border-radius: 12px;
    display: inline-flex;
    gap: 4px;
    margin-bottom: 14px;
  }
  .nav-tabs > li > a {
    border: none !important;
    border-radius: 9px !important;
    background: transparent;
    color: #475569;
    font-weight: 600;
    font-size: 12.5px;
    padding: 7px 18px;
    margin: 0 !important;
  }
  .nav-tabs > li.active > a,
  .nav-tabs > li.active > a:hover,
  .nav-tabs > li.active > a:focus {
    background: #ffffff !important;
    color: #2c2a7c !important;
    box-shadow: 0 2px 6px rgba(15, 23, 42, 0.08);
  }
  .btn-clean {
    border-radius: 10px !important;
    font-weight: 600 !important;
    font-size: 12px !important;
    padding: 7px 14px !important;
  }
  .shiny-input-container {
    margin-bottom: 0;
  }
  .leaflet-container { border-radius: 11px; }
"))

ui <- fluidPage(
  css_modern,
  div(
    class = "app-header",
    div(
      class = "brand-wrap",
      div(class = "brand-mark", "JT"),
      div(
        h2("Jawa Tengah Dashboard"),
        p(textOutput("active_region_subtitle", inline = TRUE))
      )
    ),
    div(
      style = "display:flex; gap:8px; align-items:center;",
      actionButton("reset_region", "Reset Wilayah", class = "btn-default btn-clean"),
      downloadButton("download_excel", "Unduh Excel", class = "btn-primary btn-clean", style = "background:#2c2a7c; border-color:#2c2a7c;")
    )
  ),
  tabsetPanel(
    id = "main_tab",
    tabPanel(
      "Pendidikan",
      fluidRow(
        column(4, uiOutput("edu_kpi_rls")),
        column(4, uiOutput("edu_kpi_aps")),
        column(4, uiOutput("edu_kpi_satpen"))
      ),
      fluidRow(
        column(7, div(class = "soft-card", div(class = "card-heading", "Peta Pendidikan"), leafletOutput("map_edu", height = "345px"))),
        column(5, div(class = "soft-card", div(class = "card-heading", "Siswa Negeri dan Swasta"), plotlyOutput("donut_edu", height = "345px")))
      ),
      fluidRow(
        column(6, div(class = "soft-card", div(class = "card-heading", "Putus Sekolah Menurut Jenjang dan Status"), plotlyOutput("stacked_putus_edu", height = "255px"))),
        column(6, div(class = "soft-card", div(class = "card-heading", "Partisipasi Sekolah"), plotlyOutput("aps_group_edu", height = "255px")))
      )
    ),
    tabPanel(
      "Kesehatan",
      fluidRow(
        column(4, uiOutput("health_kpi_uhh")),
        column(4, uiOutput("health_kpi_stunting")),
        column(4, uiOutput("health_kpi_tbc"))
      ),
      fluidRow(
        column(
          7,
          div(
            class = "soft-card",
            div(class = "card-heading", "Peta Kesehatan"),
            leafletOutput("map_health", height = "345px")
          )
        ),
        column(
          5,
          div(
            class = "soft-card",
            div(
              style = "display:flex; justify-content:space-between; align-items:center; gap:8px; margin-bottom:6px;",
              div(class = "card-heading", style = "margin:0;", "Komposisi Layanan Kesehatan"),
              radioButtons(
                "health_donut_mode",
                NULL,
                choices = c("Faskes" = "faskes", "Tenaga Kesehatan" = "nakes"),
                selected = "faskes",
                inline = TRUE
              )
            ),
            plotlyOutput("donut_health", height = "315px")
          )
        )
      ),
      fluidRow(
        column(
          7,
          div(
            class = "soft-card",
            div(class = "card-heading", "Perbandingan Estimasi dan Temuan TBC"),
            uiOutput("wrap_bar_tbc")
          )
        ),
        column(
          5,
          div(
            class = "soft-card",
            div(class = "card-heading", "Cakupan Imunisasi"),
            plotlyOutput("bar_imunisasi_grouped", height = "320px")
          )
        )
      )
    ),
    tabPanel(
      "Analisis dan AI",
      div(
        class = "soft-card",
        style = "overflow: visible; position: relative; z-index: 30;",
        fluidRow(
          column(
            3,
            radioButtons(
              "selected_pillar",
              "Pilihan pilar",
              choices = c("Gabungan", "Pendidikan", "Kesehatan"),
              selected = "Gabungan",
              inline = TRUE
            )
          ),
          column(
            9,
            selectizeInput(
              "selected_vars",
              "Pilih indikator inti",
              choices = CORE_VARS,
              selected = unname(CORE_VARS),
              multiple = TRUE,
              width = "100%"
            )
          )
        )
      ),
      fluidRow(
        column(
          7,
          div(class = "soft-card", div(class = "card-heading", "Peta Kelompok Wilayah"), leafletOutput("map_cluster", height = "320px")),
          div(
            class = "soft-card",
            div(class = "card-heading", "Daftar Anggota Kelompok dan Dasar Pengelompokan"),
            uiOutput("cluster_basis_note"),
            tableOutput("cluster_summary_table")
          )
        ),
        column(
          5,
          div(
            class = "ai-card",
            span(class = "ai-pill", textOutput("ai_mode_badge", inline = TRUE)),
            uiOutput("ai_narrative")
          )
        )
      )
    )
  )
)

server <- function(input, output, session) {
  selected_kode <- reactiveVal(NULL)
  
  perbaiki_nama_wilayah <- function(nama, kode = NULL) {
    nm <- trimws(gsub("\\s+", " ", as.character(nama)))
    kd <- if (!is.null(kode)) normalize_kode4(kode) else NA_character_
    if (!is.na(kd) && identical(kd, "3315")) {
      return("Kabupaten Grobogan")
    }
    if (grepl("^(kab(\\.|upaten)?\\s*)?ogan$", tolower(nm))) {
      return("Kabupaten Grobogan")
    }
    nm
  }
  
  fmt_bulat <- function(v) {
    x <- suppressWarnings(as.numeric(v))
    ifelse(
      is.na(x),
      "Belum tersedia",
      format(round(x), big.mark = ".", decimal.mark = ",", scientific = FALSE, trim = TRUE)
    )
  }
  
  gelapkan_hex <- function(hex, faktor = 0.72) {
    rgb_mat <- grDevices::col2rgb(hex) / 255
    r <- max(0, min(1, rgb_mat[1, 1] * faktor))
    g <- max(0, min(1, rgb_mat[2, 1] * faktor))
    b <- max(0, min(1, rgb_mat[3, 1] * faktor))
    grDevices::rgb(r, g, b)
  }
  
  terangkan_hex <- function(hex, campur = 0.34) {
    rgb_mat <- grDevices::col2rgb(hex) / 255
    r <- max(0, min(1, rgb_mat[1, 1] + (1 - rgb_mat[1, 1]) * campur))
    g <- max(0, min(1, rgb_mat[2, 1] + (1 - rgb_mat[2, 1]) * campur))
    b <- max(0, min(1, rgb_mat[3, 1] + (1 - rgb_mat[3, 1]) * campur))
    grDevices::rgb(r, g, b)
  }
  
  skala_radius_bulat <- function(vals, r_min = 4, r_max = 17) {
    v <- suppressWarnings(as.numeric(vals))
    ok <- !is.na(v) & is.finite(v)
    out <- rep(NA_real_, length(v))
    if (!any(ok)) return(out)
    v_min <- min(v[ok])
    v_max <- max(v[ok])
    if (v_max <= v_min) {
      out[ok] <- (r_min + r_max) / 2
    } else {
      prop <- (v[ok] - v_min) / (v_max - v_min)
      out[ok] <- round(r_min + sqrt(pmax(0, prop)) * (r_max - r_min), 1)
    }
    out
  }
  
  fit_jateng_all <- function(kode = NULL) {
    kd_lokal <- kode
    if (is.null(kd_lokal)) {
      bb <- JATENG_BBOX
      pad_lng <- 0.1
      pad_lat <- 0.1
    } else {
      target <- shp_jateng[shp_jateng$kode_wilayah == kd_lokal, ]
      if (nrow(target) == 0) target <- shp_jateng
      bb <- as.list(st_bbox(target))
      pad_lng <- max((bb$xmax - bb$xmin) * 0.3, 0.03)
      pad_lat <- max((bb$ymax - bb$ymin) * 0.3, 0.03)
    }
    
    for (mid in c("map_edu", "map_health", "map_cluster")) {
      leafletProxy(mid) %>%
        fitBounds(
          lng1 = bb$xmin - pad_lng,
          lat1 = bb$ymin - pad_lat,
          lng2 = bb$xmax + pad_lng,
          lat2 = bb$ymax + pad_lat
        )
    }
  }
  
  observeEvent(input$main_tab, {
    kd_saat_ini <- isolate(selected_kode())
    session$onFlushed(function() {
      fit_jateng_all(kd_saat_ini)
    }, once = TRUE)
  })
  
  observeEvent(input$selected_pillar, {
    pil <- PILLAR_VARS[[input$selected_pillar]]
    if (!is.null(pil)) {
      updateSelectizeInput(session, "selected_vars", selected = pil)
    }
  }, ignoreInit = TRUE)
  
  observeEvent(input$map_edu_shape_click, {
    req(input$map_edu_shape_click$id)
    kd <- normalize_kode4(gsub("^(bts|bar)_", "", input$map_edu_shape_click$id))
    selected_kode(kd)
    fit_jateng_all(kd)
  })
  
  observeEvent(input$map_edu_marker_click, {
    req(input$map_edu_marker_click$id)
    kd <- normalize_kode4(gsub("^(bts|bar)_", "", input$map_edu_marker_click$id))
    selected_kode(kd)
    fit_jateng_all(kd)
  })
  
  observeEvent(input$map_health_shape_click, {
    req(input$map_health_shape_click$id)
    kd <- normalize_kode4(gsub("^(bts|bar)_", "", input$map_health_shape_click$id))
    selected_kode(kd)
    fit_jateng_all(kd)
  })
  
  observeEvent(input$map_health_marker_click, {
    req(input$map_health_marker_click$id)
    kd <- normalize_kode4(gsub("^(bts|bar)_", "", input$map_health_marker_click$id))
    selected_kode(kd)
    fit_jateng_all(kd)
  })
  
  observeEvent(input$map_cluster_shape_click, {
    req(input$map_cluster_shape_click$id)
    kd <- normalize_kode4(input$map_cluster_shape_click$id)
    selected_kode(kd)
    fit_jateng_all(kd)
  })
  
  observeEvent(input$reset_region, {
    selected_kode(NULL)
    fit_jateng_all(NULL)
  })
  
  active_row <- reactive({
    kd <- selected_kode()
    if (is.null(kd)) return(NULL)
    sub <- df_jateng[df_jateng$kode_wilayah == kd, , drop = FALSE]
    if (nrow(sub) == 0) return(NULL)
    sub$nama_wilayah[1] <- perbaiki_nama_wilayah(sub$nama_wilayah[1], sub$kode_wilayah[1])
    sub
  })
  
  vars_terpilih <- reactive({
    vars <- input$selected_vars
    if (is.null(vars)) character(0) else vars
  })
  
  ambil_kolom_num <- function(sf_obj, nama_kolom) {
    if (nama_kolom %in% names(sf_obj)) {
      return(suppressWarnings(as.numeric(sf_obj[[nama_kolom]])))
    }
    if (exists("df_jateng", inherits = TRUE) && nama_kolom %in% names(df_jateng)) {
      idx <- match(sf_obj$kode_wilayah, df_jateng$kode_wilayah)
      return(suppressWarnings(as.numeric(df_jateng[[nama_kolom]][idx])))
    }
    rep(NA_real_, nrow(sf_obj))
  }
  
  ambil_jumlah_jenjang <- function(sf_obj, jenjang) {
    df_tmp <- sf::st_drop_geometry(sf_obj)
    if (exists("df_jateng", inherits = TRUE)) {
      kol_tambahan <- setdiff(names(df_jateng), names(df_tmp))
      if (length(kol_tambahan) > 0) {
        idx <- match(df_tmp$kode_wilayah, df_jateng$kode_wilayah)
        for (kl in kol_tambahan) {
          df_tmp[[kl]] <- df_jateng[[kl]][idx]
        }
      }
    }
    nm <- tolower(names(df_tmp))
    j <- tolower(jenjang)
    
    kandidat_langsung <- c(
      paste0("satuan_pendidikan_", j),
      paste0("satpen_", j),
      paste0("jumlah_", j),
      paste0(j, "_total")
    )
    idx_langsung <- which(nm %in% kandidat_langsung)
    if (length(idx_langsung) > 0) {
      return(suppressWarnings(as.numeric(df_tmp[[idx_langsung[1]]])))
    }
    
    idx_ns <- which(
      grepl(paste0("(^|_)", j, "(_|$)"), nm) &
        grepl("negeri|swasta", nm) &
        !grepl("putus|siswa|guru|rombel|ruang", nm)
    )
    if (length(idx_ns) > 0) {
      mat <- lapply(idx_ns, function(i) suppressWarnings(as.numeric(df_tmp[[i]])))
      return(rowSums(as.data.frame(mat), na.rm = TRUE))
    }
    
    rep(NA_real_, nrow(df_tmp))
  }
  
  skala_dalam_baris <- function(mat_asli) {
    out <- matrix(0, nrow = nrow(mat_asli), ncol = ncol(mat_asli))
    for (i in seq_len(nrow(mat_asli))) {
      r <- suppressWarnings(as.numeric(mat_asli[i, ]))
      ok <- !is.na(r) & is.finite(r) & r > 0
      if (any(ok)) {
        maks <- max(r[ok])
        out[i, ok] <- pmax(12, round((r[ok] / maks) * 100, 1))
      }
    }
    out
  }
  
  legend_minibar_html <- function(judul, bar_labels, bar_colors) {
    items <- vapply(seq_along(bar_labels), function(i) {
      sprintf(
        "<div style='display:flex;align-items:center;gap:6px;'><span style='display:inline-block;width:9px;height:9px;border-radius:2px;background:%s;'></span><span>%s</span></div>",
        bar_colors[i],
        bar_labels[i]
      )
    }, character(1))
    HTML(paste0(
      "<div style='background:rgba(255,255,255,0.95);padding:6px 10px;border-radius:8px;font-size:10px;color:#1e293b;box-shadow:0 2px 6px rgba(15,23,42,0.12);line-height:1.45;'>",
      "<div style='font-weight:700;margin-bottom:3px;'>", judul, "</div>",
      paste(items, collapse = ""),
      "</div>"
    ))
  }
  
  bangun_peta_pilihan <- function(
    shp_obj,
    fill_utama,
    nama_layer1,
    teks_baris1,
    vals_bulat,
    nama_layer2,
    teks_baris2,
    warna_bulat,
    bar_mat_tinggi,
    nama_layer3,
    judul_legenda_bar,
    bar_labels,
    bar_colors,
    teks_baris3
  ) {
    titik <- suppressWarnings(sf::st_point_on_surface(shp_obj))
    koor <- sf::st_coordinates(titik)
    jml_batang <- ncol(bar_mat_tinggi)
    
    warna_atas <- vapply(bar_colors, terangkan_hex, character(1), USE.NAMES = FALSE)
    warna_sisi <- vapply(bar_colors, gelapkan_hex, character(1), USE.NAMES = FALSE)
    
    lebar_depan <- 6.0
    dx_iso <- 3.2
    dy_iso <- 2.4
    jarak_kolom <- 2.5
    pad_kiri <- 4.0
    tinggi_maks <- 34.0
    base_y <- tinggi_maks + 6.0
    langkah_x <- lebar_depan + dx_iso + jarak_kolom
    total_w <- as.integer(ceiling(pad_kiri * 2 + jml_batang * langkah_x))
    total_h <- as.integer(ceiling(base_y + 7))
    
    ikon_bar_html <- vapply(seq_len(nrow(bar_mat_tinggi)), function(i) {
      kolom_svg <- vapply(seq_len(jml_batang), function(k) {
        nilai_pct <- suppressWarnings(as.numeric(bar_mat_tinggi[i, k]))
        if (is.na(nilai_pct) || !is.finite(nilai_pct)) nilai_pct <- 0
        h <- max(4.0, round((nilai_pct / 100.0) * tinggi_maks, 1))
        x0 <- pad_kiri + (k - 1) * langkah_x
        y_top <- base_y - h
        
        pts_depan <- sprintf(
          "%.1f,%.1f %.1f,%.1f %.1f,%.1f %.1f,%.1f",
          x0, y_top,
          x0 + lebar_depan, y_top,
          x0 + lebar_depan, base_y,
          x0, base_y
        )
        pts_sisi <- sprintf(
          "%.1f,%.1f %.1f,%.1f %.1f,%.1f %.1f,%.1f",
          x0 + lebar_depan, y_top,
          x0 + lebar_depan + dx_iso, y_top - dy_iso,
          x0 + lebar_depan + dx_iso, base_y - dy_iso,
          x0 + lebar_depan, base_y
        )
        pts_atas <- sprintf(
          "%.1f,%.1f %.1f,%.1f %.1f,%.1f %.1f,%.1f",
          x0, y_top,
          x0 + dx_iso, y_top - dy_iso,
          x0 + lebar_depan + dx_iso, y_top - dy_iso,
          x0 + lebar_depan, y_top
        )
        
        paste0(
          sprintf("<polygon points='%s' fill='%s' fill-opacity='0.96'/>", pts_depan, bar_colors[k]),
          sprintf("<polygon points='%s' fill='%s' fill-opacity='0.96'/>", pts_sisi, warna_sisi[k]),
          sprintf("<polygon points='%s' fill='%s' fill-opacity='0.98'/>", pts_atas, warna_atas[k])
        )
      }, character(1))
      
      sprintf(
        paste0(
          "<svg width='%d' height='%d' viewBox='0 0 %d %d' ",
          "style='display:block;overflow:visible;transform:translateY(-14px);pointer-events:none;'>",
          "<ellipse cx='%.1f' cy='%.1f' rx='%.1f' ry='3.2' fill='rgba(15,23,42,0.28)'/>",
          "%s",
          "</svg>"
        ),
        total_w, total_h, total_w, total_h,
        total_w / 2.0, base_y + 1.2, (total_w / 2.0) - 2.0,
        paste(kolom_svg, collapse = "")
      )
    }, character(1))
    
    peta <- leaflet(options = leafletOptions(zoomControl = TRUE, minZoom = 4)) %>%
      addPolygons(
        data = shp_indonesia,
        fillColor = "#e2e8f0",
        fillOpacity = 0.75,
        color = "#ffffff",
        weight = 0.5,
        options = pathOptions(clickable = FALSE)
      ) %>%
      addPolygons(
        data = shp_obj,
        layerId = ~kode_wilayah,
        group = nama_layer1,
        fillColor = fill_utama,
        fillOpacity = 0.92,
        color = "#ffffff",
        weight = 1.1,
        highlightOptions = highlightOptions(weight = 2.5, color = "#0f172a", bringToFront = TRUE),
        label = lapply(teks_baris1, HTML)
      )
    
    grup_overlay <- nama_layer1
    rad_bulat <- skala_radius_bulat(vals_bulat, r_min = 4, r_max = 17)
    ada_bulat <- !is.na(rad_bulat)
    if (any(ada_bulat)) {
      peta <- peta %>%
        addCircleMarkers(
          lng = as.numeric(koor[ada_bulat, 1]),
          lat = as.numeric(koor[ada_bulat, 2]),
          layerId = paste0("bts_", shp_obj$kode_wilayah[ada_bulat]),
          group = nama_layer2,
          radius = rad_bulat[ada_bulat],
          fillColor = warna_bulat,
          fillOpacity = 0.78,
          color = "#ffffff",
          weight = 1.6,
          opacity = 0.95,
          label = lapply(teks_baris2[ada_bulat], HTML)
        )
      grup_overlay <- c(grup_overlay, nama_layer2)
    }
    
    peta <- peta %>%
      addPolygons(
        data = shp_obj,
        layerId = ~paste0("bar_", kode_wilayah),
        group = nama_layer3,
        fill = TRUE,
        fillColor = "#ffffff",
        fillOpacity = 0.01,
        stroke = FALSE,
        highlightOptions = highlightOptions(weight = 2.5, color = "#0f172a", bringToFront = TRUE),
        label = lapply(teks_baris3, HTML)
      ) %>%
      addMarkers(
        lng = as.numeric(koor[, 1]),
        lat = as.numeric(koor[, 2]),
        group = nama_layer3,
        icon = makeIcon(
          iconUrl = "data:image/gif;base64,R0lGODlhAQABAIAAAAAAAP///yH5BAEAAAAALAAAAAABAAEAAAIBRAA7",
          iconWidth = 1,
          iconHeight = 1
        ),
        label = lapply(ikon_bar_html, HTML),
        labelOptions = labelOptions(
          noHide = TRUE,
          direction = "center",
          textOnly = TRUE,
          style = list("padding" = "0", "margin" = "0", "pointer-events" = "none")
        ),
        options = markerOptions(interactive = FALSE, clickable = FALSE)
      )
    grup_overlay <- c(grup_overlay, nama_layer3)
    
    peta <- peta %>%
      addLayersControl(
        overlayGroups = grup_overlay,
        options = layersControlOptions(collapsed = FALSE)
      ) %>%
      hideGroup(intersect(c(nama_layer2, nama_layer3), grup_overlay)) %>%
      addControl(
        htmltools::tags$div(class = "mc-legend-box", legend_minibar_html(judul_legenda_bar, bar_labels, bar_colors)),
        position = "bottomleft"
      )
    
    js_sync <- sprintf(
      paste(
        "function(el, x) {",
        "  var map = this;",
        "  setTimeout(function() { map.invalidateSize(); }, 220);",
        "  var namaBar = %s;",
        "  var leg = el.querySelector('.mc-legend-box');",
        "  if (leg) leg.style.display = 'none';",
        "  map.on('overlayadd', function(e) {",
        "    if (leg && e.name === namaBar) leg.style.display = '';",
        "  });",
        "  map.on('overlayremove', function(e) {",
        "    if (leg && e.name === namaBar) leg.style.display = 'none';",
        "  });",
        "}"
      ),
      jsonlite::toJSON(nama_layer3, auto_unbox = TRUE)
    )
    
    peta %>%
      fitBounds(
        JATENG_BBOX$xmin - 0.1,
        JATENG_BBOX$ymin - 0.1,
        JATENG_BBOX$xmax + 0.1,
        JATENG_BBOX$ymax + 0.1
      ) %>%
      htmlwidgets::onRender(js_sync)
  }
  
  output$active_region_subtitle <- renderText({
    ar <- active_row()
    if (is.null(ar)) {
      "Wilayah aktif Seluruh Jawa Tengah (35 kabupaten dan kota) — klik wilayah pada peta untuk zoom"
    } else {
      paste0("Wilayah aktif ", ar$nama_wilayah[1], " — klik Reset Wilayah untuk kembali ke tampilan Jawa Tengah")
    }
  })
  
  output$ai_mode_badge <- renderText({
    if (nzchar(trimws(Sys.getenv("GEMINI_API_KEY", ""))) && requireNamespace("curl", quietly = TRUE)) {
      "Otomatis Aktif"
    } else {
      "Menunggu GEMINI_API_KEY"
    }
  })
  
  output$download_excel <- downloadHandler(
    filename = function() {
      ar <- active_row()
      if (is.null(ar)) {
        "data-jateng-ringkasan.xlsx"
      } else {
        paste0("data-", gsub("[^a-zA-Z0-9]+", "-", tolower(ar$nama_wilayah[1])), ".xlsx")
      }
    },
    content = function(file) {
      ar <- active_row()
      export_df <- if (is.null(ar)) df_jateng else ar
      export_df <- export_df[, setdiff(names(export_df), "key_nama"), drop = FALSE]
      if (requireNamespace("writexl", quietly = TRUE)) {
        writexl::write_xlsx(export_df, path = file)
      } else {
        utils::write.csv(export_df, file = file, row.names = FALSE)
      }
    }
  )
  
  output$edu_kpi_rls <- renderUI({
    ar <- active_row()
    val <- if (is.null(ar)) prov_stats$rls else ar$rls_2026[1]
    sub <- if (is.null(ar)) "Rata-rata provinsi" else paste("Rata-rata Jateng", fmt_id(prov_stats$rls), "tahun")
    div(class = "soft-card kpi-card", div(class = "kpi-label", "Rata-rata Lama Sekolah"), div(class = "kpi-value", paste(fmt_id(val), "th")), div(class = "kpi-sub", sub))
  })
  
  output$edu_kpi_aps <- renderUI({
    ar <- active_row()
    val <- if (is.null(ar)) prov_stats$aps_remaja else ar$aps_16_18_2023[1]
    sub <- if (is.null(ar)) "Rata-rata provinsi" else paste("Rata-rata Jateng", fmt_id(prov_stats$aps_remaja), "%")
    div(class = "soft-card kpi-card", div(class = "kpi-label", "Partisipasi Sekolah Remaja"), div(class = "kpi-value", paste0(fmt_id(val), "%")), div(class = "kpi-sub", sub))
  })
  
  output$edu_kpi_satpen <- renderUI({
    ar <- active_row()
    val <- if (is.null(ar)) prov_stats$satpen_total else ar$satuan_pendidikan_total[1]
    sub <- if (is.null(ar)) "Total seluruh jenjang" else "Jumlah sekolah di wilayah aktif"
    div(class = "soft-card kpi-card", div(class = "kpi-label", "Jumlah Satuan Pendidikan"), div(class = "kpi-value", fmt_bulat(val)), div(class = "kpi-sub", sub))
  })
  
  output$health_kpi_uhh <- renderUI({
    ar <- active_row()
    val <- if (is.null(ar)) prov_stats$uhh else ar$uhh_2026[1]
    sub <- if (is.null(ar)) "Rata-rata provinsi" else paste("Rata-rata Jateng", fmt_id(prov_stats$uhh), "tahun")
    div(class = "soft-card kpi-card", div(class = "kpi-label", "Umur Harapan Hidup"), div(class = "kpi-value", paste(fmt_id(val), "th")), div(class = "kpi-sub", sub))
  })
  
  output$health_kpi_stunting <- renderUI({
    ar <- active_row()
    valid_n <- sum(!is.na(df_jateng$stunting_prevalensi_stunting))
    val <- if (is.null(ar)) prov_stats$stunting else ar$stunting_prevalensi_stunting[1]
    val_str <- if (is.na(val)) "Belum tersedia" else paste0(fmt_id(val), "%")
    sub <- if (is.null(ar)) {
      if (length(missing_stunting_names) > 0) {
        paste0("Rata-rata ", valid_n, " wilayah terisi")
      } else {
        "Rata-rata seluruh wilayah"
      }
    } else {
      paste("Rata-rata Jateng", fmt_id(prov_stats$stunting), "%")
    }
    div(class = "soft-card kpi-card", div(class = "kpi-label", "Prevalensi Stunting"), div(class = "kpi-value", val_str), div(class = "kpi-sub", sub))
  })
  
  output$health_kpi_tbc <- renderUI({
    ar <- active_row()
    est <- if (is.null(ar)) prov_stats$tbc_estimasi_total else ar$tbc_estimasi[1]
    tem <- if (is.null(ar)) prov_stats$tbc_temuan_total else ar$tbc_temuan[1]
    pct <- if (!is.na(est) && est > 0) (tem / est) * 100 else NA_real_
    sub <- paste0(fmt_bulat(tem), " dari ", fmt_bulat(est), " kasus")
    div(class = "soft-card kpi-card", div(class = "kpi-label", "Cakupan Temuan TBC"), div(class = "kpi-value", paste0(fmt_id(pct, 1), "%")), div(class = "kpi-sub", sub))
  })
  
  resize_js <- "function(el, x) { var map = this; setTimeout(function() { map.invalidateSize(); }, 220); }"
  
  output$map_edu <- renderLeaflet({
    nama_rapi <- mapply(perbaiki_nama_wilayah, shp_jateng$nama_wilayah, shp_jateng$kode_wilayah, USE.NAMES = FALSE)
    vals_rls <- ambil_kolom_num(shp_jateng, "rls_2026")
    vals_aps <- ambil_kolom_num(shp_jateng, "aps_16_18_2023")
    
    jml_sd <- ambil_jumlah_jenjang(shp_jateng, "sd")
    jml_smp <- ambil_jumlah_jenjang(shp_jateng, "smp")
    jml_sma <- ambil_jumlah_jenjang(shp_jateng, "sma")
    jml_smk <- ambil_jumlah_jenjang(shp_jateng, "smk")
    
    pal_rls <- if (any(!is.na(vals_rls))) {
      colorNumeric(c("#dbeafe", "#60a5fa", "#2c2a7c"), domain = vals_rls, na.color = "#cbd5e1")
    } else {
      function(x) rep("#cbd5e1", length(x))
    }
    edu_colors <- c("#f59e0b", "#10b981", "#3b82f6", "#e11d48")
    
    teks_rls <- sprintf("<b>%s</b><br/>Rata-rata lama sekolah: <b>%s th</b>", nama_rapi, fmt_id(vals_rls))
    teks_aps <- sprintf("<b>%s</b><br/>Partisipasi remaja 16–18: <b>%s%%</b>", nama_rapi, fmt_id(vals_aps))
    teks_bar_edu <- sprintf(
      paste0(
        "<b>%s</b>",
        "<br/><span style='color:%s;'>&#9632;</span> SD: <b>%s unit</b>",
        "<br/><span style='color:%s;'>&#9632;</span> SMP: <b>%s unit</b>",
        "<br/><span style='color:%s;'>&#9632;</span> SMA: <b>%s unit</b>",
        "<br/><span style='color:%s;'>&#9632;</span> SMK: <b>%s unit</b>"
      ),
      nama_rapi,
      edu_colors[1], fmt_bulat(jml_sd),
      edu_colors[2], fmt_bulat(jml_smp),
      edu_colors[3], fmt_bulat(jml_sma),
      edu_colors[4], fmt_bulat(jml_smk)
    )
    
    mat_jenjang <- cbind(SD = jml_sd, SMP = jml_smp, SMA = jml_sma, SMK = jml_smk)
    
    bangun_peta_pilihan(
      shp_obj = shp_jateng,
      fill_utama = pal_rls(vals_rls),
      nama_layer1 = "Bidang Rata-rata Lama Sekolah",
      teks_baris1 = teks_rls,
      vals_bulat = vals_aps,
      nama_layer2 = "Bulatan Ukuran APS 16–18",
      teks_baris2 = teks_aps,
      warna_bulat = "#f97316",
      bar_mat_tinggi = skala_dalam_baris(mat_jenjang),
      nama_layer3 = "Kolom 3D Jenjang (SD–SMK)",
      judul_legenda_bar = "Satuan Pendidikan (unit)",
      bar_labels = c("SD", "SMP", "SMA", "SMK"),
      bar_colors = edu_colors,
      teks_baris3 = teks_bar_edu
    )
  })
  
  output$donut_edu <- renderPlotly({
    ar <- active_row()
    neg <- if (is.null(ar)) sum(df_jateng$siswa_negeri_total, na.rm = TRUE) else ar$siswa_negeri_total[1]
    swa <- if (is.null(ar)) sum(df_jateng$siswa_swasta_total, na.rm = TRUE) else ar$siswa_swasta_total[1]
    total_lbl <- paste0(
      "<b>", fmt_bulat(neg + swa), "</b>",
      "<br><span style='font-size:10px;color:#64748b'>siswa</span>"
    )
    
    plot_ly(
      labels = c("Negeri", "Swasta"),
      values = c(neg, swa),
      type = "pie",
      hole = 0.67,
      marker = list(colors = c("#2c2a7c", "#5ea9e6"), line = list(color = "#ffffff", width = 2)),
      textposition = "inside",
      textinfo = "percent",
      insidetextfont = list(color = "#ffffff", size = 11),
      hovertemplate = "<b>%{label}</b><br>Jumlah %{value:,.0f} siswa (%{percent})<extra></extra>"
    ) %>%
      layout(
        showlegend = TRUE,
        legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.05, font = list(size = 11)),
        annotations = list(list(text = total_lbl, x = 0.5, y = 0.5, showarrow = FALSE, font = list(size = 13, color = "#0f172a"))),
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor = "rgba(0,0,0,0)",
        margin = list(t = 8, b = 28, l = 8, r = 8)
      ) %>%
      config(displayModeBar = FALSE)
  })
  
  output$stacked_putus_edu <- renderPlotly({
    ar <- active_row()
    src <- if (is.null(ar)) df_jateng else ar
    wilayah_lbl <- if (is.null(ar)) "Seluruh Jawa Tengah" else ar$nama_wilayah[1]
    
    jenjang <- factor(c("SMK", "SMA", "SMP", "SD"), levels = c("SMK", "SMA", "SMP", "SD"))
    negeri <- c(
      sum(src$smk_negeri_putus_sekolah, na.rm = TRUE),
      sum(src$sma_negeri_putus_sekolah, na.rm = TRUE),
      sum(src$smp_negeri_putus_sekolah, na.rm = TRUE),
      sum(src$sd_negeri_putus_sekolah, na.rm = TRUE)
    )
    swasta <- c(
      sum(src$smk_swasta_putus_sekolah, na.rm = TRUE),
      sum(src$sma_swasta_putus_sekolah, na.rm = TRUE),
      sum(src$smp_swasta_putus_sekolah, na.rm = TRUE),
      sum(src$sd_swasta_putus_sekolah, na.rm = TRUE)
    )
    
    plot_ly(y = jenjang) %>%
      add_bars(
        x = negeri,
        name = "Negeri",
        orientation = "h",
        width = 0.52,
        marker = list(color = "#2c2a7c"),
        hovertemplate = paste0("<b>", wilayah_lbl, " %{y} Negeri</b><br>Putus sekolah %{x:,.0f} siswa<extra></extra>")
      ) %>%
      add_bars(
        x = swasta,
        name = "Swasta",
        orientation = "h",
        width = 0.52,
        marker = list(color = "#5ea9e6"),
        hovertemplate = paste0("<b>", wilayah_lbl, " %{y} Swasta</b><br>Putus sekolah %{x:,.0f} siswa<extra></extra>")
      ) %>%
      layout(
        barmode = "stack",
        xaxis = list(title = list(text = paste("Jumlah siswa putus sekolah —", wilayah_lbl), font = list(size = 11, color = "#64748b")), gridcolor = "#f1f5f9", zeroline = FALSE),
        yaxis = list(title = "", tickfont = list(size = 11.5, color = "#1f2937")),
        legend = list(orientation = "h", x = 0, xanchor = "left", y = 1.14, font = list(size = 11)),
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor = "rgba(0,0,0,0)",
        margin = list(l = 48, r = 18, t = 28, b = 38)
      ) %>%
      config(displayModeBar = FALSE)
  })
  
  output$aps_group_edu <- renderPlotly({
    ar <- active_row()
    src <- if (is.null(ar)) df_jateng else ar
    wilayah_lbl <- if (is.null(ar)) "Rata-rata Jawa Tengah" else ar$nama_wilayah[1]
    vals <- c(
      mean(src$aps_7_12_2023, na.rm = TRUE),
      mean(src$aps_13_15_2023, na.rm = TRUE),
      mean(src$aps_16_18_2023, na.rm = TRUE)
    )
    kelompok_umur <- factor(c("Umur 16–18", "Umur 13–15", "Umur 7–12"), levels = c("Umur 16–18", "Umur 13–15", "Umur 7–12"))
    vals_rev <- rev(vals)
    
    plot_ly(
      x = round(vals_rev, 2),
      y = kelompok_umur,
      type = "bar",
      orientation = "h",
      width = 0.5,
      marker = list(color = c("#f08a6c", "#5ea9e6", "#2c2a7c")),
      text = paste0(fmt_id(vals_rev, 2), "%"),
      textposition = "outside",
      cliponaxis = FALSE,
      hovertemplate = paste0("<b>", wilayah_lbl, "</b><br>%{y} %{x:.2f}%<extra></extra>")
    ) %>%
      layout(
        xaxis = list(title = list(text = paste("Partisipasi sekolah (%) —", wilayah_lbl), font = list(size = 11, color = "#64748b")), range = c(0, 118), gridcolor = "#f1f5f9", zeroline = FALSE),
        yaxis = list(title = "", tickfont = list(size = 11, color = "#1f2937")),
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor = "rgba(0,0,0,0)",
        margin = list(l = 86, r = 34, t = 14, b = 38)
      ) %>%
      config(displayModeBar = FALSE)
  })
  
  output$map_health <- renderLeaflet({
    nama_rapi <- mapply(perbaiki_nama_wilayah, shp_jateng$nama_wilayah, shp_jateng$kode_wilayah, USE.NAMES = FALSE)
    vals_stunting <- ambil_kolom_num(shp_jateng, "stunting_prevalensi_stunting")
    vals_imun <- ambil_kolom_num(shp_jateng, "imunisasi_persentase_imunisasi_bayi_lengkap")
    
    fk_pusk <- ambil_kolom_num(shp_jateng, "faskes_puskesmas_2023")
    fk_klinik <- ambil_kolom_num(shp_jateng, "faskes_klinik_pratama_2023")
    fk_rsu <- ambil_kolom_num(shp_jateng, "faskes_rumah_sakit_umum_2023")
    fk_rsk <- ambil_kolom_num(shp_jateng, "faskes_rumah_sakit_khusus_2023")
    
    pal_stunting <- if (any(!is.na(vals_stunting))) {
      colorNumeric(c("#fee2e2", "#f59e7e", "#dc4c3e"), domain = vals_stunting, na.color = "#cbd5e1")
    } else {
      function(x) rep("#cbd5e1", length(x))
    }
    health_colors <- c("#1d4ed8", "#059669", "#7c3aed", "#f59e0b")
    
    teks_stunting <- sprintf(
      "<b>%s</b><br/>Prevalensi stunting: <b>%s</b>",
      nama_rapi,
      ifelse(is.na(vals_stunting), "Belum tersedia", paste0(fmt_id(vals_stunting), "%"))
    )
    teks_imun <- sprintf("<b>%s</b><br/>Imunisasi bayi lengkap: <b>%s%%</b>", nama_rapi, fmt_id(vals_imun))
    teks_bar_health <- sprintf(
      paste0(
        "<b>%s</b>",
        "<br/><span style='color:%s;'>&#9632;</span> Puskesmas: <b>%s unit</b>",
        "<br/><span style='color:%s;'>&#9632;</span> Klinik Pratama: <b>%s unit</b>",
        "<br/><span style='color:%s;'>&#9632;</span> RS Umum: <b>%s unit</b>",
        "<br/><span style='color:%s;'>&#9632;</span> RS Khusus: <b>%s unit</b>"
      ),
      nama_rapi,
      health_colors[1], fmt_bulat(fk_pusk),
      health_colors[2], fmt_bulat(fk_klinik),
      health_colors[3], fmt_bulat(fk_rsu),
      health_colors[4], fmt_bulat(fk_rsk)
    )
    
    mat_faskes <- cbind(
      Puskesmas = fk_pusk,
      Klinik = fk_klinik,
      RSU = fk_rsu,
      RSK = fk_rsk
    )
    
    bangun_peta_pilihan(
      shp_obj = shp_jateng,
      fill_utama = pal_stunting(vals_stunting),
      nama_layer1 = "Bidang Prevalensi Stunting",
      teks_baris1 = teks_stunting,
      vals_bulat = vals_imun,
      nama_layer2 = "Bulatan Ukuran Imunisasi Bayi",
      teks_baris2 = teks_imun,
      warna_bulat = "#047857",
      bar_mat_tinggi = skala_dalam_baris(mat_faskes),
      nama_layer3 = "Kolom 3D Faskes (4 Jenis)",
      judul_legenda_bar = "Fasilitas Kesehatan (unit)",
      bar_labels = c("Puskesmas", "Klinik Pratama", "RS Umum", "RS Khusus"),
      bar_colors = health_colors,
      teks_baris3 = teks_bar_health
    )
  })
  
  output$donut_health <- renderPlotly({
    ar <- active_row()
    src <- if (is.null(ar)) df_jateng else ar
    mode_donut <- if (is.null(input$health_donut_mode)) "faskes" else input$health_donut_mode
    
    if (identical(mode_donut, "nakes")) {
      kol_nakes <- c(
        "Tenaga Medis",
        "Psikologi Klinis",
        "Tenaga Keperawatan",
        "Tenaga Kebidanan",
        "Tenaga Kefarmasian",
        "Tenaga Kesehatan Masyarakat",
        "Tenaga Kesehatan Lingkungan",
        "Tenaga Gizi",
        "Tenaga Keterapianfisik",
        "Tenaga Keteknisan Medis",
        "Tenaga Teknik Biomedika"
      )
      kol_nakes <- intersect(kol_nakes, names(src))
      vals <- vapply(kol_nakes, function(k) sum(src[[k]], na.rm = TRUE), numeric(1))
      keep <- !is.na(vals) & vals > 0
      vals <- vals[keep]
      lbls <- names(vals)
      satuan <- "nakes"
    } else {
      lbls <- c("Puskesmas", "Klinik Pratama", "RS Umum", "RS Khusus")
      vals <- c(
        sum(src$faskes_puskesmas_2023, na.rm = TRUE),
        sum(src$faskes_klinik_pratama_2023, na.rm = TRUE),
        sum(src$faskes_rumah_sakit_umum_2023, na.rm = TRUE),
        sum(src$faskes_rumah_sakit_khusus_2023, na.rm = TRUE)
      )
      satuan <- "faskes"
    }
    
    total_lbl <- paste0(
      "<b>", fmt_bulat(sum(vals, na.rm = TRUE)), "</b>",
      "<br><span style='font-size:10px;color:#64748b'>", satuan, "</span>"
    )
    
    pal_donut <- c(
      "#2c2a7c", "#10b981", "#f08a6c", "#5ea9e6", "#f59e0b",
      "#6366f1", "#14b8a6", "#ec4899", "#8b5cf6", "#0ea5e9", "#94a3b8"
    )
    
    plot_ly(
      labels = lbls,
      values = vals,
      type = "pie",
      hole = 0.67,
      marker = list(colors = pal_donut[seq_along(lbls)], line = list(color = "#ffffff", width = 2)),
      textposition = "inside",
      textinfo = "percent",
      insidetextfont = list(color = "#ffffff", size = 10),
      hovertemplate = paste0("<b>%{label}</b><br>Jumlah %{value:,.0f} ", satuan, " (%{percent})<extra></extra>")
    ) %>%
      layout(
        showlegend = TRUE,
        legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.16, font = list(size = 8.8)),
        annotations = list(list(text = total_lbl, x = 0.5, y = 0.5, showarrow = FALSE, font = list(size = 13, color = "#0f172a"))),
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor = "rgba(0,0,0,0)",
        margin = list(t = 6, b = 46, l = 8, r = 8)
      ) %>%
      config(displayModeBar = FALSE)
  })
  
  output$wrap_bar_tbc <- renderUI({
    tinggi <- if (is.null(selected_kode())) "460px" else "170px"
    plotlyOutput("bar_tbc_grouped", height = tinggi)
  })
  
  output$bar_tbc_grouped <- renderPlotly({
    kd <- selected_kode()
    d <- df_jateng %>% arrange(tbc_estimasi)
    if (!is.null(kd)) {
      d <- d %>% filter(kode_wilayah == kd)
    }
    d$nama_wilayah <- mapply(perbaiki_nama_wilayah, d$nama_wilayah, d$kode_wilayah, USE.NAMES = FALSE)
    satu_baris <- nrow(d) == 1
    d$nama_wilayah <- factor(d$nama_wilayah, levels = d$nama_wilayah)
    batas_x <- max(c(d$tbc_estimasi, d$tbc_temuan), na.rm = TRUE) * 1.16
    
    plot_ly(d, y = ~nama_wilayah) %>%
      add_bars(
        x = ~tbc_estimasi,
        name = "Estimasi kasus",
        orientation = "h",
        width = if (satu_baris) 0.24 else 0.36,
        marker = list(color = "#f08a6c", cornerradius = 3),
        text = if (satu_baris) fmt_bulat(d$tbc_estimasi) else NULL,
        textposition = "outside",
        cliponaxis = FALSE,
        hovertemplate = "<b>%{y}</b><br>Estimasi %{x:,.0f} kasus<extra></extra>"
      ) %>%
      add_bars(
        x = ~tbc_temuan,
        name = "Temuan kasus",
        orientation = "h",
        width = if (satu_baris) 0.24 else 0.36,
        marker = list(color = "#2c2a7c", cornerradius = 3),
        text = if (satu_baris) fmt_bulat(d$tbc_temuan) else NULL,
        textposition = "outside",
        cliponaxis = FALSE,
        hovertemplate = "<b>%{y}</b><br>Temuan %{x:,.0f} kasus<extra></extra>"
      ) %>%
      layout(
        barmode = "group",
        bargap = if (satu_baris) 0.35 else 0.22,
        bargroupgap = 0.14,
        xaxis = list(title = "Jumlah Kasus TBC", range = c(0, batas_x), gridcolor = "#f1f5f9", zeroline = FALSE),
        yaxis = list(title = "", dtick = 1, tickfont = list(size = if (satu_baris) 11.5 else 9.2, color = "#1e293b")),
        legend = list(orientation = "h", x = 0, xanchor = "left", y = if (satu_baris) 1.24 else 1.06, font = list(size = 11)),
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor = "rgba(0,0,0,0)",
        margin = list(l = 142, r = 38, t = 28, b = 36)
      ) %>%
      config(displayModeBar = FALSE)
  })
  
  output$bar_imunisasi_grouped <- renderPlotly({
    ar <- active_row()
    src <- if (is.null(ar)) df_jateng else ar
    wilayah_lbl <- if (is.null(ar)) "Rata-rata Jawa Tengah" else ar$nama_wilayah[1]
    
    kategori <- factor(
      c("Imunisasi Bayi Lengkap", "Campak-Rubela MR1"),
      levels = c("Imunisasi Bayi Lengkap", "Campak-Rubela MR1")
    )
    vals_wil <- c(
      mean(src$imunisasi_persentase_imunisasi_bayi_lengkap, na.rm = TRUE),
      mean(src$imunisasi_persentase_mr1, na.rm = TRUE)
    )
    vals_jateng <- c(
      mean(df_jateng$imunisasi_persentase_imunisasi_bayi_lengkap, na.rm = TRUE),
      mean(df_jateng$imunisasi_persentase_mr1, na.rm = TRUE)
    )
    
    plot_ly(x = kategori) %>%
      add_bars(
        y = round(vals_wil, 1),
        name = wilayah_lbl,
        width = 0.22,
        marker = list(color = "#1c355e", cornerradius = 4),
        text = paste0(fmt_id(vals_wil, 1), "%"),
        textposition = "outside",
        textfont = list(size = 11, color = "#1c355e"),
        cliponaxis = FALSE,
        hovertemplate = paste0("<b>", wilayah_lbl, "</b><br>%{x} %{y:.1f}%<extra></extra>")
      ) %>%
      add_bars(
        y = round(vals_jateng, 1),
        name = "Rata-rata Jateng",
        width = 0.22,
        marker = list(color = "#2a9d8f", cornerradius = 4),
        text = paste0(fmt_id(vals_jateng, 1), "%"),
        textposition = "outside",
        textfont = list(size = 11, color = "#2a9d8f"),
        cliponaxis = FALSE,
        hovertemplate = "<b>Rata-rata Jateng</b><br>%{x} %{y:.1f}%<extra></extra>"
      ) %>%
      layout(
        barmode = "group",
        bargap = 0.36,
        bargroupgap = 0.14,
        yaxis = list(title = "", range = c(0, 118), gridcolor = "#f1f5f9", zeroline = FALSE),
        xaxis = list(title = "", tickfont = list(size = 11, color = "#334155")),
        legend = list(orientation = "h", x = 0, xanchor = "left", y = 1.14, font = list(size = 10.5)),
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor = "rgba(0,0,0,0)",
        margin = list(l = 32, r = 16, t = 30, b = 36)
      ) %>%
      config(displayModeBar = FALSE)
  })
  
  cluster_df <- reactive({
    compute_clusters(df_jateng, vars_terpilih(), k = 3)
  })
  
  spearman_df <- reactive({
    compute_spearman_pairs(df_jateng, vars_terpilih())
  })
  
  output$map_cluster <- renderLeaflet({
    shp_c <- shp_jateng %>% left_join(cluster_df(), by = "kode_wilayah")
    shp_c$nama_wilayah <- mapply(perbaiki_nama_wilayah, shp_c$nama_wilayah, shp_c$kode_wilayah, USE.NAMES = FALSE)
    pal <- colorFactor(
      palette = c("#2c2a7c", "#5ea9e6", "#f08a6c", "#cbd5e1", "#e2e8f0"),
      levels = c("Capaian tinggi", "Menengah", "Prioritas gabungan", "Data stunting kosong", "Data indikator belum lengkap"),
      na.color = "#cbd5e1"
    )
    lbl <- sprintf(
      "<b>%s</b><br/>Kelompok %s",
      shp_c$nama_wilayah,
      shp_c$kelompok
    ) %>% lapply(HTML)
    
    leaflet(options = leafletOptions(zoomControl = TRUE, minZoom = 4)) %>%
      addPolygons(
        data = shp_indonesia,
        fillColor = "#e2e8f0",
        fillOpacity = 0.75,
        color = "#ffffff",
        weight = 0.5,
        options = pathOptions(clickable = FALSE)
      ) %>%
      addPolygons(
        data = shp_c,
        layerId = ~kode_wilayah,
        fillColor = ~pal(kelompok),
        fillOpacity = 0.95,
        color = "#ffffff",
        weight = 1.1,
        highlightOptions = highlightOptions(weight = 2.5, color = "#0f172a", bringToFront = TRUE),
        label = lbl
      ) %>%
      addLegend(
        position = "bottomright",
        pal = pal,
        values = shp_c$kelompok,
        title = "Kelompok"
      ) %>%
      fitBounds(
        JATENG_BBOX$xmin - 0.1,
        JATENG_BBOX$ymin - 0.1,
        JATENG_BBOX$xmax + 0.1,
        JATENG_BBOX$ymax + 0.1
      ) %>%
      htmlwidgets::onRender(resize_js)
  })
  
  output$cluster_basis_note <- renderUI({
    vars <- intersect(vars_terpilih(), names(VAR_LABELS))
    nama_dasar <- if (length(vars) > 0) paste(unname(VAR_LABELS[vars]), collapse = ", ") else "belum ada indikator terpilih"
    tags$p(
      style = "font-size:11.5px; color:#64748b; margin:0 0 8px 0;",
      paste0("Pengelompokan K-Means memakai ", length(vars), " indikator aktif yaitu ", nama_dasar, ".")
    )
  })
  
  output$cluster_summary_table <- renderTable({
    vars <- intersect(vars_terpilih(), names(df_jateng))
    gab <- df_jateng %>%
      left_join(cluster_df(), by = "kode_wilayah")
    gab$nama_wilayah <- mapply(perbaiki_nama_wilayah, gab$nama_wilayah, gab$kode_wilayah, USE.NAMES = FALSE)
    
    daftar_grup <- split(gab, gab$kelompok)
    rows <- lapply(names(daftar_grup), function(nm_kl) {
      sub <- daftar_grup[[nm_kl]]
      rata_txt <- if (length(vars) > 0) {
        paste(
          vapply(vars, function(kol) {
            val <- mean(sub[[kol]], na.rm = TRUE)
            if (is.nan(val)) {
              paste0(VAR_LABELS[[kol]], " kosong")
            } else {
              paste0(VAR_LABELS[[kol]], " ", fmt_id(val, 2))
            }
          }, character(1)),
          collapse = " | "
        )
      } else {
        "Belum ada indikator"
      }
      
      data.frame(
        Kelompok = nm_kl,
        Jumlah = nrow(sub),
        `Anggota Wilayah` = paste(sort(sub$nama_wilayah), collapse = ", "),
        `Rata-rata Indikator Dasar` = rata_txt,
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
    })
    
    do.call(rbind, rows)
  }, striped = TRUE, bordered = FALSE, spacing = "xs")
  
  output$ai_narrative <- renderUI({
    kd <- selected_kode()
    row_df <- if (!is.null(kd)) {
      df_jateng[df_jateng$kode_wilayah == kd, , drop = FALSE]
    } else {
      brebes <- df_jateng[df_jateng$kode_wilayah == "3329", , drop = FALSE]
      if (nrow(brebes) > 0) brebes else df_jateng[1, , drop = FALSE]
    }
    row_df$nama_wilayah[1] <- perbaiki_nama_wilayah(row_df$nama_wilayah[1], row_df$kode_wilayah[1])
    
    cl_tbl <- cluster_df()
    cl <- cl_tbl$kelompok[match(row_df$kode_wilayah[1], cl_tbl$kode_wilayah)]
    if (is.na(cl)) cl <- "Menengah"
    
    teks <- generate_auto_ai_summary(row_df, cl, spearman_df(), vars_terpilih())
    teks <- gsub("\\b(Kab(\\.|upaten)?\\s*)?ogan\\b", "Kabupaten Grobogan", teks, ignore.case = TRUE)
    baris <- trimws(strsplit(teks, "\n", fixed = TRUE)[[1]])
    baris <- baris[nzchar(baris)]
    
    div(
      class = "ai-body",
      tags$p(style = "font-weight:700; color:#0f172a;", baris[1]),
      lapply(baris[-1], function(b) tags$p(b))
    )
  })
}

shinyApp(ui = ui, server = server)
