# 7_sliekshni_confidence.R
# Sugām specifiski sliekšņi BirdNET confidence skalā (aizstāj 6_GLMM.R sliekšņus).
#
# Ko dara citādi nekā 6_GLMM.R:
#  1) lieto labotos datus (rezultati/TP_FP_FN_rezultati.csv, 2026-12-15);
#  2) slieksni meklē tieši BirdNET confidence vērtībās, nevis GLMM varbūtībā;
#  3) rādītājus mēra ar krustenisko validāciju, kur viens ieraksts vienmēr ir
#     tikai vienā daļā (slieksni nekad nepārbauda uz ierakstiem, no kuriem tas iegūts).
#
# Palaišana: no repozitorija saknes mapes. Repozitorija failus nemaina;
# rezultātus raksta mapē, kas norādīta mainīgajā izvade.

library(dplyr)
library(tidyr)
library(readr)
library(readxl)
library(lme4)

repo    <- if (exists("repo"))   repo   else "."
izvade  <- if (exists("izvade")) izvade else "sliekshni_confidence"
dir.create(izvade, showWarnings = FALSE, recursive = TRUE)

N_FOLDS     <- 5
N_REPEAT    <- 200   # atkārtojumi sliekšņa krusteniskajai validācijai
N_BOOT      <- 2000  # bootstrap atkārtojumi sliekšņa intervālam
N_REPEAT_ME <- 10    # atkārtojumi GLMM modeļu salīdzinājumam
set.seed(4)


# 1. Dati ----
det <- read_csv(file.path(repo, "rezultati/TP_FP_FN_rezultati.csv"), show_col_types = FALSE) %>%
  filter(!is.na(confidence), overlap == 0) %>%
  mutate(rec = paste(audio_file, site_id))

det_visas <- det   # visas Latvijas sarakstā esošās sugas, vajadzīgas 6. sadaļai

# Tie paši atlases kritēriji kā darbā
sugas <- det %>%
  group_by(scientific_name) %>%
  summarise(TP = sum(TP), FP = sum(FP), n = n(), .groups = "drop") %>%
  filter(TP >= 30, FP >= 10, n >= 50) %>%
  arrange(desc(n)) %>%
  pull(scientific_name)

det <- det %>% filter(scientific_name %in% sugas)

# Manuālās atzīmes (site_id labojumi tādi paši kā 5_kludu_matrica.R)
klausitie <- read_csv(file.path(repo, "rezultati/klausitie_ieraksti.csv"), show_col_types = FALSE) %>%
  transmute(audio_file, site_id = as.numeric(site_id))
izlase_q1 <- read_csv(file.path(repo, "rezultati/ierakstu_atlase.csv"), show_col_types = FALSE) %>%
  filter(quadrant == "Q1") %>%
  distinct(audio_file, site_id) %>%
  mutate(site_id = as.numeric(site_id))
viena_vieta <- izlase_q1 %>% add_count(audio_file, name = "k") %>% filter(k == 1) %>%
  transmute(audio_file, site_izlase = site_id)

man <- read_excel(file.path(repo, "manuali_klausits/manual.xlsx")) %>%
  mutate(manual_id = row_number(),
         scientific_name = tolower(trimws(scientific_name)),
         site_id = as.numeric(site_id)) %>%
  left_join(izlase_q1 %>% mutate(ir = TRUE), by = c("audio_file", "site_id")) %>%
  left_join(viena_vieta, by = "audio_file") %>%
  mutate(site_id = if_else(is.na(ir) & !is.na(site_izlase), site_izlase, site_id)) %>%
  semi_join(klausitie, by = c("audio_file", "site_id")) %>%
  filter(scientific_name %in% sugas)

# Katrai manuālajai atzīmei: augstākā confidence starp BirdNET segmentiem,
# kas ar to pārklājas vismaz 0,5 s (0, ja tādu nav)
man_conf <- man %>%
  left_join(det %>% transmute(scientific_name, audio_file, site_id, s = start, e = end, confidence),
            by = c("scientific_name", "audio_file", "site_id"), relationship = "many-to-many") %>%
  mutate(ok = !is.na(confidence) & (pmin(end, e) - pmax(start, s)) >= 0.5) %>%
  group_by(scientific_name, manual_id) %>%
  summarise(rec = paste(first(audio_file), first(site_id)),
            maxconf = max(c(0, confidence[ok])), .groups = "drop")


# 2. Palīgfunkcijas ----
auc <- function(y, x) {
  r <- rank(x); p <- sum(y == 1); q <- sum(y == 0)
  if (p == 0 || q == 0) return(NA_real_)
  (sum(r[y == 1]) - p * (p + 1) / 2) / (p * q)
}

# Kāda daļa vērtību x ir vismaz t (katram t)
dala_virs <- function(x, t) 1 - findInterval(t, sort(x), left.open = TRUE) / length(x)

f1 <- function(p, r) 2 * p * r / (p + r)

# Youden slieksnis confidence skalā: detekciju patur, ja confidence >= slieksnis
youden <- function(y, x) {
  if (length(unique(y)) < 2) return(NA_real_)
  u <- sort(unique(x))
  kand <- c(u[1], (u[-1] + u[-length(u)]) / 2)
  kand[which.max(dala_virs(x[y == 1], kand) - dala_virs(x[y == 0], kand))]
}

metrikas <- function(y, patur) {
  tp <- sum(y == 1 & patur); fp <- sum(y == 0 & patur)
  p <- if (tp + fp > 0) tp / (tp + fp) else NA_real_
  c(precision = p,
    tp_paturetas = tp / sum(y == 1),
    fp_izmestas  = 1 - fp / sum(y == 0))
}

# Ierakstus sadala daļās; ieraksti ar un bez FP sadalīti atsevišķi
dalas <- function(d, k) {
  r <- d %>% group_by(rec) %>% summarise(ar_fp = any(response == 0), .groups = "drop") %>%
    group_by(ar_fp) %>% mutate(f = sample(rep_len(sample(k), n()))) %>% ungroup()
  r$f[match(d$rec, r$rec)]
}


# 3. Sliekšņi un krusteniskā validācija ----
viena_suga <- function(s) {
  d <- det %>% filter(scientific_name == s)
  y <- d$response; x <- d$confidence
  t_visi <- youden(y, x)
  mc <- man_conf %>% filter(scientific_name == s)
  kur <- match(mc$rec, d$rec)   # atzīmes ierakstos bez šīs sugas detekcijām: NA (netrāpītas)

  cv <- t(replicate(N_REPEAT, {
    f <- dalas(d, N_FOLDS); robeza <- numeric(nrow(d))
    for (k in seq_len(N_FOLDS)) robeza[f == k] <- youden(y[f != k], x[f != k])
    m <- metrikas(y, x >= robeza)
    rec_cv <- mean(!is.na(kur) & mc$maxconf > 0 & mc$maxconf >= robeza[pmax(kur, 1, na.rm = TRUE)])
    c(m, recall = rec_cv, F1 = f1(m[["precision"]], rec_cv))
  }))

  # Intervāls: izlozē veselus ierakstus, nevis atsevišķas detekcijas
  idx <- split(seq_len(nrow(d)), d$rec)
  bt <- replicate(N_BOOT, { i <- unlist(idx[sample(length(idx), replace = TRUE)]); youden(y[i], x[i]) })
  ba <- replicate(N_BOOT, { i <- unlist(idx[sample(length(idx), replace = TRUE)]); auc(y[i], x[i]) })

  # Vietu tests: slieksni iegūst pārējās vietās, pārbauda atstātajā
  pv <- logical(nrow(d))
  for (v in unique(d$site_id)) {
    tr <- d$site_id != v
    t <- youden(y[tr], x[tr]); pv[!tr] <- if (is.na(t)) NA else x[!tr] >= t
  }
  ok <- !is.na(pv)
  vt <- if (any(ok)) metrikas(y[ok], pv[ok]) else c(NA, NA, NA)

  tibble(
    suga = s, n = nrow(d), TP = sum(y == 1), FP = sum(y == 0),
    ieraksti = n_distinct(d$rec), ieraksti_ar_TP = n_distinct(d$rec[y == 1]), vietas = n_distinct(d$site_id),
    AUC = auc(y, x), AUC_lo = quantile(ba, .025, na.rm = TRUE), AUC_hi = quantile(ba, .975, na.rm = TRUE),
    slieksnis = t_visi, sl_lo = quantile(bt, .025, na.rm = TRUE), sl_hi = quantile(bt, .975, na.rm = TRUE),
    precision_bez = mean(y == 1),
    precision_cv = mean(cv[, 1]), tp_paturetas_cv = mean(cv[, 2]), fp_izmestas_cv = mean(cv[, 3]),
    precision_vieta = vt[1], tp_paturetas_vieta = vt[2], fp_izmestas_vieta = vt[3],
    precision_05 = metrikas(y, x >= .5)[1], tp_paturetas_05 = metrikas(y, x >= .5)[2],
    atzimes = nrow(mc), recall_bez = mean(mc$maxconf > 0), recall_cv = mean(cv[, "recall"]),
    recall_05 = mean(mc$maxconf >= .5), atzimes_bez_detekcijas = sum(mc$maxconf == 0),
    F1_bez = f1(precision_bez, recall_bez), F1_cv = mean(cv[, "F1"])
  )
}
rezultats <- bind_rows(lapply(sugas, viena_suga))


# 4. Vai meta modeļa informācija palīdz? (tās pašas GLMM formulas kā darbā) ----
formulas <- list(
  M1 = response ~ conf_z + (1 | site_id),
  M2 = response ~ conf_z + site_z + (1 | site_id),
  M3 = response ~ conf_z + week_z + (1 | site_id))

z <- function(v) { s <- sd(v); if (is.na(s) || s == 0) rep(0, length(v)) else (v - mean(v)) / s }
fit <- function(f, d) suppressWarnings(suppressMessages(tryCatch(
  glmer(f, data = d, family = binomial,
        control = glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))),
  error = function(e) NULL)))

glmm_suga <- function(s) {
  d <- det %>% filter(scientific_name == s) %>%
    filter(!is.na(site_confidence), !is.na(site_week_confidence)) %>%
    mutate(conf_z = z(confidence), site_z = z(site_confidence), week_z = z(site_week_confidence))
  pilnie <- lapply(formulas, fit, d = d)
  cvauc <- replicate(N_REPEAT_ME, {
    f <- dalas(d, N_FOLDS)
    vapply(formulas, function(fo) {
      p <- rep(NA_real_, nrow(d))
      for (k in seq_len(N_FOLDS)) {
        m <- fit(fo, d[f != k, ])
        if (!is.null(m)) p[f == k] <- predict(m, d[f == k, ], type = "response", allow.new.levels = TRUE)
      }
      ok <- !is.na(p); auc(d$response[ok], p[ok])
    }, 0)
  })
  tibble(suga = s, modelis = names(formulas),
         AIC = vapply(pilnie, function(m) if (is.null(m)) NA_real_ else AIC(m), 0),
         singular = vapply(pilnie, function(m) if (is.null(m)) NA else isSingular(m), NA),
         b_conf = vapply(pilnie, function(m) if (is.null(m)) NA_real_ else fixef(m)[["conf_z"]], 0),
         b_meta = vapply(pilnie, function(m) if (is.null(m) || length(fixef(m)) < 3) NA_real_ else fixef(m)[[3]], 0),
         AUC_cv = rowMeans(cvauc), AUC_cv_conf = auc(d$response, d$confidence))
}
glmm <- bind_rows(lapply(sugas, glmm_suga))


# 5. Vai katrai sugai vajag savu slieksni? ----
# Vienās un tajās pašās daļās salīdzina sugu sliekšņus ar vienu kopīgu slieksni
# (kopīgais: lielākais vidējais Youden J starp sugām apmācības daļās).
rezgis <- seq(0.10, 0.60, by = 0.01)
kopigais <- function(d) {
  J <- sapply(split(d, d$scientific_name), function(q)
    if (n_distinct(q$response) < 2) rep(NA_real_, length(rezgis)) else
      dala_virs(q$confidence[q$response == 1], rezgis) - dala_virs(q$confidence[q$response == 0], rezgis))
  rezgis[which.max(rowMeans(J, na.rm = TRUE))]
}
salidz <- bind_rows(lapply(seq_len(100), function(i) {
  f <- dalas(det, N_FOLDS)
  a <- b <- numeric(nrow(det))
  for (k in seq_len(N_FOLDS)) {
    tr <- f != k
    b[!tr] <- kopigais(det[tr, ])
    for (s in sugas) {
      w <- det$scientific_name == s
      a[!tr & w] <- youden(det$response[tr & w], det$confidence[tr & w])
    }
  }
  bind_rows(lapply(sugas, function(s) {
    w <- det$scientific_name == s; y <- det$response[w]; x <- det$confidence[w]
    bind_rows(c(suga = s, variants = "sugas", metrikas(y, x >= a[w])),
              c(suga = s, variants = "kopigs", metrikas(y, x >= b[w])))
  }))
})) %>%
  mutate(across(c(precision, tp_paturetas, fp_izmestas), as.numeric),
         J = tp_paturetas + fp_izmestas - 1) %>%
  group_by(suga, variants) %>%
  summarise(across(c(precision, tp_paturetas, fp_izmestas, J), mean), .groups = "drop")
kopigais_slieksnis <- kopigais(det)


# 6. Meta modelis kā filtrs visām sugām ----
# Patur tikai detekcijas, kurām BirdNET meta modeļa varbūtība ir vismaz META_MIN.
# Ja vērtības nav, meta modelis (min_confidence = 0.01) sugu šajā vietā neparedz,
# un detekcija tiek izņemta. META_MIN nav pielāgots šiem datiem.
META_MIN <- 0.03
filtri <- list(
  bez_filtra           = rep(TRUE, nrow(det_visas)),
  vieta                = coalesce(det_visas$site_confidence, 0) >= META_MIN,
  vieta_nedela         = coalesce(det_visas$site_week_confidence, 0) >= META_MIN)
meta_filtrs <- bind_rows(lapply(names(filtri), function(v) {
  palikusas <- det_visas[filtri[[v]], ]
  bind_rows(lapply(c(0.1, 0.23, 0.5, 0.7), function(s) {
    d <- filter(palikusas, confidence >= s)
    tibble(filtrs = v, slieksnis = s, detekcijas = nrow(d), TP = sum(d$TP), FP = sum(d$FP),
           precision = mean(d$TP),
           sugas_iznemtas = n_distinct(det_visas$scientific_name) - n_distinct(palikusas$scientific_name),
           TP_zaudetas = sum(det_visas$TP[det_visas$confidence >= s]) - sum(d$TP))
  }))
}))


# 7. Saglabā ----
write_csv(rezultats, file.path(izvade, "sliekshni_confidence.csv"))
write_csv(glmm, file.path(izvade, "glmm_modelu_salidzinajums.csv"))
write_csv(salidz, file.path(izvade, "kopigs_pret_sugu_slieksni.csv"))
write_csv(meta_filtrs, file.path(izvade, "meta_filtrs.csv"))
cat("Kopīgais slieksnis visām", length(sugas), "sugām:", kopigais_slieksnis, "\n")
