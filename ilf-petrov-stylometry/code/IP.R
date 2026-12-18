# ===
# 01_prepare_corpora.R
# Единая подготовка данных: очистка романа «Двенадцать стульев» от сносок,
# разметка 42 глав и 3 частей, подготовка контрольных текстов (Булгаков, Заяицкий).
# ===

suppressPackageStartupMessages({
  library(stringi)
})

# --- Пути к исходным данным ---
ips_path <- "C:/Users/lagun/Downloads/IPS.txt"
bd_path  <- "C:/Users/lagun/OneDrive/Documents/BD.txt"
by_path  <- "C:/Users/lagun/OneDrive/Documents/BY.txt"
zk_path  <- "C:/Users/lagun/OneDrive/Documents/ZK.txt"

base_dir <- "C:/Users/lagun/OneDrive/Documents/corpus_ready"
ref_src  <- file.path(base_dir, "reference_set")
out_root <- file.path(base_dir, "clean_pipeline")

dir.create(file.path(out_root, "test_set"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(out_root, "controls_clean"), recursive = TRUE, showWarnings = FALSE)

# --- 1. Универсальное чтение в UTF-8 ---
read_utf8 <- function(path) {
  if (!file.exists(path)) stop("Файл не найден: ", path)
  raw_bytes <- readBin(path, what = "raw", n = file.info(path)$size)
  probe <- rawToChar(raw_bytes[seq_len(min(length(raw_bytes), 2e6L))])
  det <- tryCatch(stringi::stri_enc_detect(probe)[[1]], error = function(e) NULL)
  enc <- if (!is.null(det) && nrow(det) > 0L) as.character(det$Encoding[1]) else "windows-1251"
  
  txt <- tryCatch(iconv(rawToChar(raw_bytes), from = enc, to = "UTF-8"), error = function(e) NA_character_)
  if (is.na(txt)) txt <- iconv(rawToChar(raw_bytes), from = "windows-1251", to = "UTF-8")
  gsub("\r\n?", "\n", txt)
}

# --- 2. Удаление сносок [1 - ...] и [[1 - ...]] с балансом скобок ---
clean_footnotes <- function(txt) {
  chars <- strsplit(txt, "", fixed = TRUE)[[1]]
  n <- length(chars)
  keep <- rep(TRUE, n)
  i <- 1L
  removed <- 0L
  
  while (i <= n) {
    if (chars[i] == "[" && grepl("^\\[+[0-9]+[[:space:]]*[-–—]", paste(chars[i:min(n, i + 40L)], collapse = ""), perl = TRUE)) {
      depth <- 0L
      k <- i
      while (k <= n) {
        if (chars[k] == "[") depth <- depth + 1L
        if (chars[k] == "]") {
          depth <- depth - 1L
          if (depth == 0L) break
        }
        k <- k + 1L
      }
      if (k <= n && depth == 0L) {
        keep[i:k] <- FALSE
        removed <- removed + 1L
        i <- k + 1L
        next
      }
    }
    i <- i + 1L
  }
  list(text = trimws(paste(chars[keep], collapse = "")), n_removed = removed)
}

write_utf8 <- function(txt, path) {
  con <- file(path, open = "wb")
  on.exit(close(con), add = TRUE)
  writeLines(txt, con = con, useBytes = TRUE)
}

# --- 3. Обработка романа «Двенадцать стульев» ---
raw_novel <- read_utf8(ips_path)
res_novel <- clean_footnotes(raw_novel)
novel_txt <- res_novel$text

cat(sprintf("Роман: слов до очистки = %d, после = %d (удалено сносок: %d)\n",
            sum(stringi::stri_count_words(raw_novel)),
            sum(stringi::stri_count_words(novel_txt)),
            res_novel$n_removed))

write_utf8(novel_txt, file.path(out_root, "test_set", "dvenadtsat_stulev.txt"))

# Разметка 42 глав и 3 частей
lines <- strsplit(novel_txt, "\n", fixed = TRUE)[[1]]
header_idx <- which(grepl("^\\s*Глава\\s+[IVXLC]+\\s*$", lines))
cum_words <- cumsum(replace(stringi::stri_count_words(lines), is.na(stringi::stri_count_words(lines)), 0L))

chapters <- do.call(rbind, lapply(seq_along(header_idx), function(ii) {
  h <- header_idx[ii]
  next_h <- if (ii < length(header_idx)) header_idx[ii + 1L] else length(lines) + 1L
  s_word <- if (h == 1L) 1L else as.integer(cum_words[h - 1L] + 1L)
  e_word <- as.integer(cum_words[next_h - 1L])
  
  roman <- sub("^\\s*Глава\\s+([IVXLC]+)\\s*$", "\\1", lines[h])
  j <- h + 1L
  while (j < next_h && !nzchar(trimws(lines[j]))) j <- j + 1L
  sub_t <- if (j < next_h) trimws(lines[j]) else ""
  
  part_id <- if (ii <= 14L) 1L else if (ii <= 30L) 2L else 3L
  part_title <- c("Часть I. Старгородский лев", "Часть II. В Москве", "Часть III. Сокровище мадам Петуховой")[part_id]
  
  data.frame(
    part_id = part_id, part_title = part_title,
    chapter_id = ii, title = if (nzchar(sub_t)) paste0("Глава ", roman, ". ", sub_t) else paste0("Глава ", roman),
    start_word = s_word, end_word = e_word, n_words = e_word - s_word + 1L,
    stringsAsFactors = FALSE
  )
}))

write.csv(chapters, file.path(out_root, "chapter_boundaries.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# --- 4. Подготовка контрольных текстов (Булгаков и Заяицкий) ---
write_utf8(clean_footnotes(read_utf8(bd_path))$text, file.path(out_root, "controls_clean", "bulgakov_control_01.txt"))
write_utf8(clean_footnotes(read_utf8(by_path))$text, file.path(out_root, "controls_clean", "bulgakov_control_02.txt"))

zk_clean <- clean_footnotes(read_utf8(zk_path))$text
paras <- strsplit(zk_clean, "\n+")[[1]]
mid <- floor(length(paras) / 2L)
write_utf8(paste(paras[1:mid], collapse = "\n"), file.path(out_root, "controls_clean", "zayaitsky_control_01.txt"))
write_utf8(paste(paras[(mid + 1L):length(paras)], collapse = "\n"), file.path(out_root, "controls_clean", "zayaitsky_control_02.txt"))

cat("=== 01_prepare_corpora.R успешно завершён ===\n")

# ===
# 02_run_stylometry.R
# Расчёт иерархической кластеризации (CA) и скользящего окна (rolling.classify)
# для всех 5 корпусов (A–E), взвешенная агрегация по 42 главам и 3 частям.
# ===

suppressPackageStartupMessages({
  library(stylo)
})

set.seed(123)

base_dir     <- "C:/Users/lagun/OneDrive/Documents/corpus_ready"
ref_src      <- file.path(base_dir, "reference_set")
out_root     <- file.path(base_dir, "clean_pipeline")
ctrl_src     <- file.path(out_root, "controls_clean")
test_file    <- file.path(out_root, "test_set", "dvenadtsat_stulev.txt")
chapter_path <- file.path(out_root, "chapter_boundaries.csv")

if (!file.exists(test_file) || !file.exists(chapter_path)) {
  stop("Сначала запустите 01_prepare_corpora.R")
}

chapters <- read.csv(chapter_path, stringsAsFactors = FALSE, fileEncoding = "UTF-8")

# --- Конфигурация 5 экспериментов (A–E) ---
ilf_main <- c("ilf_1923_1925_01.txt", "ilf_1925_1928_02.txt", "ilf_1929_1932_03.txt")
pet_main <- c("petrov_satira_1924_1927_01.txt", "petrov_satira_1927_02.txt",
              "petrov_satira_1928_1929_03.txt", "petrov_satira_1929_1932_04.txt")
A_files  <- c(ilf_main, pet_main)

D_files <- c(
  A_files, "ilf_core_zapisnye_knizhki.txt", "petrov_core_ostrov_mira.txt",
  "petrov_articles_1941_1942_01.txt", "petrov_memoirs_1939_1942_01.txt",
  "petrov_ocherki_1937_1939_01.txt", "petrov_war_1941_01.txt",
  "petrov_war_1942_01.txt", "petrov_war_1942_02.txt"
)

ctrl_files <- c("bulgakov_control_01.txt", "bulgakov_control_02.txt",
                "zayaitsky_control_01.txt", "zayaitsky_control_02.txt")

experiments <- list(
  list(name = "A_main",      type = "main",        ref = A_files, ctrl = character(0)),
  list(name = "B_notebooks", type = "sensitivity", ref = c(A_files, "ilf_core_zapisnye_knizhki.txt"), ctrl = character(0)),
  list(name = "C_play",      type = "sensitivity", ref = c(A_files, "petrov_core_ostrov_mira.txt"),   ctrl = character(0)),
  list(name = "D_full",      type = "diagnostic",  ref = D_files, ctrl = character(0)),
  list(name = "E_controls",  type = "control",     ref = A_files, ctrl = ctrl_files)
)

slice_size <- 5000L
step_size  <- 500L
summary_list <- list()

for (exp in experiments) {
  run_dir <- file.path(out_root, exp$name)
  if (dir.exists(run_dir)) unlink(run_dir, recursive = TRUE)
  dir.create(file.path(run_dir, "reference_set"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(run_dir, "test_set"), recursive = TRUE, showWarnings = FALSE)
  
  file.copy(file.path(ref_src, exp$ref), file.path(run_dir, "reference_set", exp$ref), overwrite = TRUE)
  if (length(exp$ctrl) > 0L) {
    file.copy(file.path(ctrl_src, exp$ctrl), file.path(run_dir, "reference_set", exp$ctrl), overwrite = TRUE)
  }
  file.copy(test_file, file.path(run_dir, "test_set", basename(test_file)), overwrite = TRUE)
  
  old_wd <- setwd(run_dir)
  cat(sprintf("\n=== Запуск %s ===\n", exp$name))
  
  # 1. Кластерный анализ (CA, 200 MFW) — сохраняем объект для отрисовки
  ca200 <- stylo(
    gui = FALSE, corpus.dir = "reference_set", analysis.type = "CA",
    distance.measure = "delta", mfw.min = 200, mfw.max = 200,
    write.png.file = FALSE, write.pdf.file = FALSE, display.on.screen = FALSE
  )
  saveRDS(ca200, paste0(exp$name, "_ca200.rds"))
  
  # 2. Скользящее окно (rolling.classify) для mfw = 200 и 100
  authors <- if (exp$name == "E_controls") c("ilf", "petrov", "bulgakov", "zayaitsky") else c("ilf", "petrov")
  
  for (mfw_val in c(200L, 100L)) {
    roll_obj <- rolling.classify(
      gui = FALSE, training.corpus.dir = "reference_set", test.corpus.dir = "test_set",
      slice.size = slice_size, slice.overlap = slice_size - step_size,
      classification.method = "delta", mfw = mfw_val,
      write.png.file = FALSE, write.pdf.file = FALSE, display.on.screen = FALSE
    )
    saveRDS(roll_obj, paste0(exp$name, "_rolling_mfw", mfw_val, ".rds"))
    
    cr <- roll_obj$classification.results
    if (is.list(cr) && !is.data.frame(cr) && !is.null(cr$y)) cr <- cr$y
    classes <- if (is.matrix(cr) || is.data.frame(cr)) as.character(cr[, 1]) else as.character(cr)
    n <- length(classes)
    
    centers <- seq(slice_size / 2L, by = step_size, length.out = n)
    sl <- data.frame(
      slice_id   = seq_len(n),
      position   = centers,
      start_word = centers - (slice_size / 2L) + 1L,
      end_word   = centers + (slice_size / 2L),
      class      = classes,
      stringsAsFactors = FALSE
    )
    write.csv(sl, paste0(exp$name, "_slices_mfw", mfw_val, ".csv"), row.names = FALSE, fileEncoding = "UTF-8")
    
    # Взвешенная агрегация по 42 главам
    by_ch <- chapters[, c("part_id", "part_title", "chapter_id", "title", "n_words")]
    by_ch$overlap_words <- 0
    for (a in authors) by_ch[[paste0("words_", a)]] <- 0
    
    for (i in seq_len(n)) {
      ov <- pmax(0, pmin(sl$end_word[i], chapters$end_word) - pmax(sl$start_word[i], chapters$start_word) + 1)
      by_ch$overlap_words <- by_ch$overlap_words + ov
      if (sl$class[i] %in% authors) {
        by_ch[[paste0("words_", sl$class[i])]] <- by_ch[[paste0("words_", sl$class[i])]] + ov
      }
    }
    for (a in authors) {
      by_ch[[paste0("share_", a)]] <- round(by_ch[[paste0("words_", a)]] / pmax(1, by_ch$overlap_words), 4)
    }
    write.csv(by_ch, paste0(exp$name, "_by_chapter_mfw", mfw_val, ".csv"), row.names = FALSE, fileEncoding = "UTF-8")
    
    # Агрегация по 3 частям романа
    agg_cols <- c("overlap_words", paste0("words_", authors))
    by_part <- aggregate(by_ch[, agg_cols], by = list(part_id = by_ch$part_id, part_title = by_ch$part_title), FUN = sum)
    for (a in authors) {
      by_part[[paste0("share_", a)]] <- round(by_part[[paste0("words_", a)]] / by_part$overlap_words, 4)
    }
    write.csv(by_part, paste0(exp$name, "_by_part_mfw", mfw_val, ".csv"), row.names = FALSE, fileEncoding = "UTF-8")
    
    # Запись в общую сводку
    shares <- prop.table(table(factor(sl$class, levels = c("ilf", "petrov", "bulgakov", "zayaitsky"))))
    summary_list[[length(summary_list) + 1L]] <- data.frame(
      run_name = exp$name, corpus_type = exp$type, mfw = mfw_val, n_slices = n,
      share_ilf = round(as.numeric(shares["ilf"]), 4),
      share_petrov = round(as.numeric(shares["petrov"]), 4),
      share_bulgakov = round(as.numeric(shares["bulgakov"]), 4),
      share_zayaitsky = round(as.numeric(shares["zayaitsky"]), 4),
      stringsAsFactors = FALSE
    )
  }
  unlink("stylo_config.txt")
  setwd(old_wd)
}

summary_df <- do.call(rbind, summary_list)
write.csv(summary_df, file.path(out_root, "summary_all_runs.csv"), row.names = FALSE, fileEncoding = "UTF-8")
print(summary_df)
cat("=== 02_run_stylometry.R успешно завершён ===\n")

# ===
# 03_plot_figures.R
# Отрисовка полного комплекта графиков в едином презентационном стиле:
# Ильф (#C00000), Петров (#007A33), Булгаков (#0055A5), Заяицкий (#333333).
# ===

out_root     <- "C:/Users/lagun/OneDrive/Documents/corpus_ready/clean_pipeline"
fig_dir      <- file.path(out_root, "figures")
chapter_path <- file.path(out_root, "chapter_boundaries.csv")

dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)
chapters <- read.csv(chapter_path, stringsAsFactors = FALSE, fileEncoding = "UTF-8")

PAL <- c(ilf = "#C00000", petrov = "#007A33", bulgakov = "#0055A5", zayaitsky = "#333333")

LABELS_RU <- c(
  "ilf_1923_1925_01"             = "Ильф: фельетоны 1923–1925",
  "ilf_1925_1928_02"             = "Ильф: фельетоны 1925–1928",
  "ilf_1929_1932_03"             = "Ильф: фельетоны 1929–1932",
  "ilf_core_zapisnye_knizhki"    = "Ильф: записные книжки",
  "petrov_satira_1924_1927_01"   = "Петров: сатира 1924–1927",
  "petrov_satira_1927_02"        = "Петров: сатира 1927",
  "petrov_satira_1928_1929_03"   = "Петров: сатира 1928–1929",
  "petrov_satira_1929_1932_04"   = "Петров: сатира 1929–1932",
  "petrov_core_ostrov_mira"      = "Петров: пьеса «Остров мира»",
  "petrov_ocherki_1937_1939_01"  = "Петров: очерки 1937–1939",
  "petrov_memoirs_1939_1942_01"  = "Петров: воспоминания",
  "petrov_articles_1941_1942_01" = "Петров: статьи 1941–1942",
  "petrov_war_1941_01"           = "Петров: фронт 1941",
  "petrov_war_1942_01"           = "Петров: фронт 1942 (1)",
  "petrov_war_1942_02"           = "Петров: фронт 1942 (2)",
  "bulgakov_control_01"          = "Булгаков: Дьяволиада, 1924",
  "bulgakov_control_02"          = "Булгаков: Роковые яйца, 1925",
  "zayaitsky_control_01"         = "Заяицкий: Остров Люлю, ч. 1",
  "zayaitsky_control_02"         = "Заяицкий: Остров Люлю, ч. 2"
)

get_author_color <- function(raw_name) {
  auth <- sub("_.*$", "", raw_name)
  ifelse(auth %in% names(PAL), PAL[auth], "#555555")
}

# --- Функция 1: Дендрограмма CA ---
plot_ca_tree <- function(rds_path, out_png, title_txt, h_px = 1100, right_mar = 18.5, lbl_cex = 1.3) {
  ca_obj <- readRDS(rds_path)
  hc <- hclust(as.dist(ca_obj$distance.table), method = "ward.D")
  raw_names <- hc$labels
  hc$labels <- ifelse(raw_names %in% names(LABELS_RU), LABELS_RU[raw_names], raw_names)
  col_map <- setNames(get_author_color(raw_names), hc$labels)
  
  dend <- dendrapply(as.dendrogram(hc), function(n) {
    if (is.leaf(n)) {
      lbl <- attr(n, "label")
      col <- col_map[lbl]
      attr(n, "nodePar") <- list(pch = 19, cex = 1.15, col = col, lab.col = col, lab.cex = lbl_cex, font = 2)
    }
    n
  })
  
  png(out_png, width = 1800, height = h_px, res = 180)
  par(mar = c(5, 2, 4, right_mar), cex.axis = 1.15, cex.lab = 1.2)
  plot(dend, horiz = TRUE, main = "", xlab = "Расстояние Дельты Бёрроуза (метод Варда)")
  mtext(title_txt, side = 3, line = 1.5, adj = 0.25, font = 2, cex = 1.3)
  dev.off()
}

# --- Функция 2: Поглавная диаграмма ---
plot_by_chapter <- function(csv_path, out_png, title_txt, is_4authors = FALSE) {
  by_ch <- read.csv(csv_path, stringsAsFactors = FALSE, fileEncoding = "UTF-8")
  if (is_4authors) {
    mat <- rbind(ilf = by_ch$share_ilf, petrov = by_ch$share_petrov,
                 bulgakov = by_ch$share_bulgakov, zayaitsky = by_ch$share_zayaitsky)
    cols <- PAL[c("ilf", "petrov", "bulgakov", "zayaitsky")]
    leg_txt <- c("И. Ильф", "Е. Петров", "М. Булгаков", "С. Заяицкий")
  } else {
    mat <- rbind(ilf = by_ch$share_ilf, petrov = by_ch$share_petrov)
    cols <- PAL[c("ilf", "petrov")]
    leg_txt <- c("И. Ильф", "Е. Петров")
  }
  
  png(out_png, width = 1800, height = 880, res = 160)
  par(mar = c(5, 5, 5.5, 2), cex.lab = 1.2, cex.axis = 1.1)
  barplot(mat, beside = FALSE, names.arg = by_ch$chapter_id, col = cols, border = "white",
          ylim = c(0, 1.05), main = "", ylab = "Доля сигнала в главе", xlab = "Порядковый номер главы (1–42)")
  abline(h = 0.5, col = "black", lwd = 2, lty = 2)
  mtext(title_txt, side = 3, line = 3.2, font = 2, cex = 1.35)
  legend("top", inset = c(0, -0.14), xpd = TRUE, horiz = TRUE, bty = "n",
         legend = c(leg_txt, "Порог 50%"), fill = c(cols, NA), border = c(rep("white", length(cols)), NA),
         lty = c(rep(NA, length(cols)), 2), lwd = c(rep(NA, length(cols)), 2),
         col = c(rep(NA, length(cols)), "black"), cex = 1.1)
  dev.off()
}

# --- Функция 3: Цветная лента по тексту романа (Timeline) ---
plot_timeline <- function(csv_path, out_png, title_txt, is_4authors = FALSE) {
  sl <- read.csv(csv_path, stringsAsFactors = FALSE, fileEncoding = "UTF-8")
  png(out_png, width = 1800, height = 680, res = 160)
  par(mar = c(5, 2.5, 5.5, 2.5), cex.lab = 1.2, cex.axis = 1.1)
  plot(NULL, xlim = c(0, max(sl$position) + 1000), ylim = c(0, 1.18),
       yaxt = "n", ylab = "", main = "", xlab = "Позиция центра окна в романе (слово)")
  
  cols <- PAL[sl$class]
  rect(sl$position - 250, 0, sl$position + 250, 1, col = cols, border = NA)
  
  part_starts <- chapters$start_word[chapters$chapter_id %in% c(15L, 31L)]
  abline(v = part_starts, col = "white", lwd = 3.5)
  abline(v = part_starts, col = "navy", lwd = 2.5, lty = 2)
  text(c(1500, part_starts + 1000), 1.09,
       labels = c("Часть I. Старгород", "Часть II. В Москве", "Часть III. Сокровище"),
       pos = 4, col = "navy", font = 2, cex = 1.15)
  
  mtext(title_txt, side = 3, line = 3.2, font = 2, cex = 1.35)
  if (is_4authors) {
    legend("top", inset = c(0, -0.19), xpd = TRUE, horiz = TRUE, bty = "n",
           legend = c("И. Ильф", "Е. Петров", "М. Булгаков", "С. Заяицкий"),
           fill = PAL[c("ilf", "petrov", "bulgakov", "zayaitsky")], border = NA, cex = 1.1)
  } else {
    legend("top", inset = c(0, -0.19), xpd = TRUE, horiz = TRUE, bty = "n",
           legend = c("И. Ильф", "Е. Петров"), fill = PAL[c("ilf", "petrov")], border = NA, cex = 1.15)
  }
  dev.off()
}

# 1. Дендрограммы (Корпус A, Корпус E, диагностика Корпуса D)
plot_ca_tree(file.path(out_root, "A_main", "A_main_ca200.rds"),
             file.path(fig_dir, "CA_A_mfw200.png"),
             "Кластерный анализ эталонного корпуса A (200 MFW, Classic Delta)")

plot_ca_tree(file.path(out_root, "E_controls", "E_controls_ca200.rds"),
             file.path(fig_dir, "CA_E_mfw200.png"),
             "Кластерный анализ контрольного корпуса E (200 MFW, Classic Delta)", h_px = 1200, lbl_cex = 1.2)

plot_ca_tree(file.path(out_root, "D_full", "D_full_ca200.rds"),
             file.path(fig_dir, "CA_D_mfw200.png"),
             "Диагностическая кластеризация полного корпуса D (15 текстов)", h_px = 1400, lbl_cex = 1.05)

# 2. Многомерное шкалирование (MDS) для Корпуса E
ca_e <- readRDS(file.path(out_root, "E_controls", "E_controls_ca200.rds"))
mds_coords <- cmdscale(as.dist(ca_e$distance.table), k = 2)
raw_r <- rownames(mds_coords)
ru_r  <- ifelse(raw_r %in% names(LABELS_RU), LABELS_RU[raw_r], raw_r)
col_r <- get_author_color(raw_r)

png(file.path(fig_dir, "MDS_E_mfw200.png"), width = 1600, height = 1100, res = 170)
par(mar = c(5, 5, 4.5, 2), cex.lab = 1.2, cex.axis = 1.1)
plot(mds_coords[, 1], mds_coords[, 2], pch = 19, cex = 1.8, col = col_r,
     xlim = range(mds_coords[, 1]) * 1.35, ylim = range(mds_coords[, 2]) * 1.25,
     xlab = "Измерение 1", ylab = "Измерение 2", main = "")
abline(h = 0, v = 0, col = "grey75", lty = 2)
text(mds_coords[, 1], mds_coords[, 2], labels = ru_r, pos = 3, offset = 0.6, col = col_r, font = 2, cex = 1.05)
mtext("Многомерное шкалирование контрольного корпуса E (200 MFW, Classic Delta)", side = 3, line = 1.8, font = 2, cex = 1.3)
dev.off()

# 3. Графики по главам и лентам для Корпуса A (200 и 100 MFW)
for (mfw in c(200, 100)) {
  plot_by_chapter(file.path(out_root, "A_main", sprintf("A_main_by_chapter_mfw%d.csv", mfw)),
                  file.path(fig_dir, sprintf("chapters_A_mfw%d.png", mfw)),
                  sprintf("Взвешенная доля авторских сигналов по главам (Корпус A, %d MFW)", mfw), FALSE)
  plot_timeline(file.path(out_root, "A_main", sprintf("A_main_slices_mfw%d.csv", mfw)),
                file.path(fig_dir, sprintf("timeline_A_mfw%d.png", mfw)),
                sprintf("Динамика доминирующего сигнала по тексту романа (Корпус A, %d MFW)", mfw), FALSE)
}

# 4. Графики по главам и лентам для Корпуса E (200 и 100 MFW)
for (mfw in c(200, 100)) {
  plot_by_chapter(file.path(out_root, "E_controls", sprintf("E_controls_by_chapter_mfw%d.csv", mfw)),
                  file.path(fig_dir, sprintf("chapters_E_mfw%d.png", mfw)),
                  sprintf("Доля сигналов с контрольными авторами по главам (Корпус E, %d MFW)", mfw), TRUE)
  plot_timeline(file.path(out_root, "E_controls", sprintf("E_controls_slices_mfw%d.csv", mfw)),
                file.path(fig_dir, sprintf("timeline_E_mfw%d.png", mfw)),
                sprintf("Динамика сигналов с учётом контрольных авторов (Корпус E, %d MFW)", mfw), TRUE)
}

# 5. Сводная диаграмма по 3 частям романа (Корпус A: 200 MFW vs 100 MFW)
p200 <- read.csv(file.path(out_root, "A_main", "A_main_by_part_mfw200.csv"), fileEncoding = "UTF-8")
p100 <- read.csv(file.path(out_root, "A_main", "A_main_by_part_mfw100.csv"), fileEncoding = "UTF-8")

png(file.path(fig_dir, "parts_A_comparison.png"), width = 1600, height = 900, res = 160)
par(mar = c(5, 5, 5.5, 2), cex.lab = 1.2, cex.axis = 1.1)
mat_parts <- rbind(
  "Ильф (200 MFW)"   = p200$share_ilf,
  "Петров (200 MFW)" = p200$share_petrov,
  "Ильф (100 MFW)"   = p100$share_ilf,
  "Петров (100 MFW)" = p100$share_petrov
)
bp <- barplot(mat_parts, beside = TRUE, names.arg = c("Часть I. Старгород", "Часть II. Москва", "Часть III. Сокровище"),
              col = c("#C00000", "#007A33", "#E57373", "#81C784"), border = "white", ylim = c(0, 1.05),
              ylab = "Доля сигнала в части романа", main = "")
text(bp, mat_parts + 0.03, labels = sprintf("%.1f%%", mat_parts * 100), cex = 0.95, font = 2)
mtext("Сравнение долей по частям романа при 200 и 100 MFW (Корпус A)", side = 3, line = 3.2, font = 2, cex = 1.35)
legend("top", inset = c(0, -0.14), xpd = TRUE, horiz = TRUE, bty = "n",
       legend = rownames(mat_parts), fill = c("#C00000", "#007A33", "#E57373", "#81C784"), border = NA, cex = 1.05)
dev.off()
cat("=== 03_plot_figures.R успешно завершён! Все 12 графиков в:", fig_dir, "===\n")