options(na.action = "na.fail", digits = 9, warn = 1, stringsAsFactors = FALSE)
stopifnot(dir.exists("Codes"))
dir.create("Results", showWarnings = FALSE)
baslangic <- Sys.time()
kaynak <- Sys.getenv("GYKA_VERI", "")
if (!nzchar(kaynak) && file.exists("veri_klasoru.txt")) kaynak <- trimws(readLines("veri_klasoru.txt", n = 1, warn = FALSE, encoding = "UTF-8"))
stopifnot("Mikro veri klasörü GYKA_VERI ya da veri_klasoru.txt ile verilmeli" = nzchar(kaynak) && dir.exists(kaynak))
girdi <- file.path(kaynak, "gyka_2023_2025.rds")
parquet <- file.path(kaynak, "yetiskin_2025.parquet")
sonuc <- "Results"
den <- file.path(sonuc, "denetim")
kayit <- file.path(sonuc, "log")
ekler <- file.path(sonuc, "Supplementary")
onb <- file.path("R_Data ve Python Data", "onbellek")
fv <- file.path("R_Data ve Python Data", "figur_verileri")
for (k in c(den, kayit, ekler, onb, fv)) dir.create(k, showWarnings = FALSE, recursive = TRUE)
isci <- as.integer(Sys.getenv("ANALIZ_ISCI", "14"))
yeniden <- Sys.getenv("ONBELLEK_YENILE", "0") == "1"
Sys.setenv(OMP_NUM_THREADS = "1", OPENBLAS_NUM_THREADS = "1")

yaz <- function(x, ad, yer = sonuc) {
  write.csv(x, file.path(yer, paste0(ad, ".csv")), row.names = FALSE, na = "", fileEncoding = "UTF-8")
  invisible(x)
}
adim <- function(...) {
  s <- paste0(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "  ", paste0(...))
  cat(s, "\n")
  cat(s, "\n", file = file.path(kayit, "adimlar.log"), append = TRUE)
}
onbellek <- function(ad, ifade) {
  yol <- file.path(onb, paste0(ad, ".rds"))
  if (file.exists(yol) && !yeniden) return(readRDS(yol))
  deger <- ifade
  saveRDS(deger, yol)
  deger
}

cluster_cov <- function(scores, id) {
  sums <- rowsum(as.matrix(scores), id, reorder = FALSE)
  g <- nrow(sums)
  stopifnot(g > 1)
  crossprod(sums) * g / (g - 1)
}

fit_margins <- function(d, exposure, rhs, response = "both") {
  f <- reformulate(c(exposure, rhs), response)
  d$wn <- d$w / mean(d$w)
  fit <- glm(f, data = d, weights = wn, family = quasibinomial(), x = TRUE, y = TRUE,
             control = glm.control(epsilon = 1e-10, maxit = 80))
  stopifnot(fit$converged, !anyNA(coef(fit)), nobs(fit) == nrow(d))
  X <- fit$x
  wgt <- d$wn
  mu <- fitted(fit)
  inv <- solve(crossprod(X, X * (wgt * mu * (1 - mu))))
  ib <- (X * (wgt * (fit$y - mu))) %*% inv
  lev <- levels(d[[exposure]])
  inf <- matrix(0, nrow(d), length(lev))
  est <- numeric(length(lev))
  for (j in seq_along(lev)) {
    new <- d
    new[[exposure]] <- factor(rep(lev[j], nrow(d)), levels = lev)
    Xj <- model.matrix(delete.response(terms(fit)), new, contrasts.arg = fit$contrasts)
    stopifnot(identical(colnames(Xj), colnames(X)))
    pj <- plogis(drop(Xj %*% coef(fit)))
    est[j] <- weighted.mean(pj, wgt)
    grad <- colSums(Xj * (wgt * pj * (1 - pj))) / sum(wgt)
    inf[, j] <- wgt * (pj - est[j]) / sum(wgt) + drop(ib %*% grad)
  }
  stopifnot(max(abs(colSums(inf))) < 1e-5)
  V <- cluster_cov(inf, d$id)
  se <- sqrt(diag(V))
  list(est = est, V = V, inf = inf, id = d$id, fit = fit, mu = mu,
       tab = data.frame(group = lev, pct = 100 * est, se = 100 * se,
                        lo = 100 * (est - qnorm(.975) * se), hi = 100 * (est + qnorm(.975) * se)))
}

satir <- function(ad, est, se) {
  data.frame(contrast = ad, diff_pp = 100 * est, se_pp = 100 * se,
             lo = 100 * (est - qnorm(.975) * se), hi = 100 * (est + qnorm(.975) * se),
             p = 2 * pnorm(-abs(est / se)), row.names = NULL)
}

contr <- function(m, C, adjust = TRUE) {
  est <- drop(C %*% m$est)
  se <- sqrt(diag(C %*% m$V %*% t(C)))
  s <- satir(rownames(C), est, se)
  s$p_holm <- if (adjust) p.adjust(s$p, "holm") else NA_real_
  s
}

global <- function(m, C) {
  b <- C %*% m$est
  W <- drop(crossprod(b, solve(C %*% m$V %*% t(C), b)))
  data.frame(chisq = W, df = nrow(C), p = pchisq(W, nrow(C), lower.tail = FALSE))
}

degisim <- function(m_once, m_sonra, k, ad) {
  stopifnot(identical(m_once$id, m_sonra$id))
  u <- drop(m_sonra$inf %*% k - m_once$inf %*% k)
  est <- sum(k * (m_sonra$est - m_once$est))
  satir(ad, est, sqrt(cluster_cov(u, m_once$id)[1, 1]))
}

oran_etki <- function(d, pay, payda) {
  B <- sum(d$w * payda)
  r <- sum(d$w * pay * payda) / B
  list(r = r, u = d$w * payda * (pay - r) / B)
}

oran <- function(d, pay, payda = rep(1, nrow(d))) {
  e <- oran_etki(d, pay, payda)
  se <- sqrt(cluster_cov(e$u, d$id)[1, 1])
  data.frame(n = sum(payda), hane = length(unique(d$id[payda == 1])), olay = sum(pay * payda),
             pct = 100 * e$r, se = 100 * se,
             lo = 100 * (e$r - qnorm(.975) * se), hi = 100 * (e$r + qnorm(.975) * se))
}

secim <- function(d, sorulan, olcut) {
  bir <- rep(1, nrow(d))
  a <- oran_etki(d, sorulan, bir)
  b <- oran_etki(d, sorulan, olcut)
  s <- oran(d, sorulan, bir)
  f <- oran(d, sorulan, olcut)
  fark <- satir("found_minus_asked", b$r - a$r, sqrt(cluster_cov(b$u - a$u, d$id)[1, 1]))
  data.frame(asked_n = s$olay, asked_pct = s$pct, asked_lo = s$lo, asked_hi = s$hi,
             below_n = f$n, found_n = f$olay, found_pct = f$pct, found_lo = f$lo, found_hi = f$hi,
             missed_n = f$n - f$olay, missed_pct = 100 - f$pct,
             fark_pp = fark$diff_pp, fark_lo = fark$lo, fark_hi = fark$hi, fark_p = fark$p)
}

adim("Aşama 0: girdiler okunuyor")
md5 <- unname(tools::md5sum(c(girdi, parquet)))
z <- as.data.frame(readRDS(girdi))
writeLines(c(paste0("rds\t", basename(girdi), "\tMD5 ", md5[1], "\tsatır ", nrow(z), "\tsütun ", ncol(z)),
             paste0("parquet\t", basename(parquet), "\tMD5 ", md5[2]),
             paste0("R\t", R.version.string),
             paste0("çalışma\t", format(baslangic, "%Y-%m-%d %H:%M:%S"), "\t", Sys.info()[["sysname"]], " ", Sys.info()[["release"]], "\t", Sys.info()[["machine"]])),
           file.path(kayit, "girdiler.txt"), useBytes = TRUE)
stopifnot(md5[1] == "6f026efe1dda8fd6ceef7db2f1a054f3", nrow(z) == 239985)

sutun <- c("yil", "FK070", "f_kayit", "hane_buyuklugu", "hane_kimlik", "fert_kimlik", "FERT_ID", "FK240",
           "FB030", "FY050", "FY020", "FY030", "FY060", "FY070", "FY080", "MODUL1_F_8", "MODUL1_F_9",
           "gunluk_meyve", "gunluk_sebze", "meyve_siklik", "sebze_siklik", "FB100", "FE030", "FK090",
           "gelir_dilim5", "esdeger_gelir", "goreli_esdeger_gelir", "HB030", "HB050", "FS020", "FS030", "FS050",
           "HE040", "HE090", "HE100", "HE110", "MODUL1_F_14", "MODUL2_F_2", "MODUL1_F_2", "MODUL1_F_10", "bki", "bki_supheli")
stopifnot(all(sutun %in% names(z)))
z <- z[, sutun]
z0 <- subset(z, yil == 2025 & FK070 >= 65)
n65 <- table(z0$hane_kimlik)
yillar <- sapply(2023:2025, function(y) sum(z$yil == y & z$FK070 >= 65 & z$f_kayit == 1))

z3 <- subset(z, FK070 >= 65 & f_kayit == 1 & yil %in% 2023:2025)
stopifnot(all(z3$FY050 %in% 1:3), all(is.finite(z3$FB030) & z3$FB030 > 0),
          all(z3$hane_buyuklugu >= 1), !anyNA(z3$hane_kimlik))
z3$alone <- as.integer(z3$hane_buyuklugu == 1)
z3$no <- as.integer(z3$FY050 != 1)
z3$w <- z3$FB030
z3$id <- z3$hane_kimlik

x <- subset(z0, f_kayit == 1)
model_degiskenleri <- c("FK070", "FK090", "FE030", "gelir_dilim5", "HB030", "FS020", "FS030", "FB100",
                        "hane_buyuklugu", "FY050", "FY020", "FY030", "FY060", "FY070", "FY080",
                        "MODUL1_F_8", "MODUL1_F_9", "HE040", "HE090", "HE100", "HE110", "MODUL1_F_14",
                        "MODUL2_F_2", "MODUL1_F_10", "goreli_esdeger_gelir", "esdeger_gelir", "FB030", "hane_kimlik")
eksik <- sapply(x[, model_degiskenleri], function(v) sum(is.na(v)))
yaz(data.frame(degisken = names(eksik), bos = unname(eksik)), "eksik_veri", den)
stopifnot(nrow(x) == 8998, length(unique(x$hane_kimlik)) == 6682, !anyDuplicated(x$fert_kimlik),
          all(is.finite(x$FB030) & x$FB030 > 0), all(x$FY050 %in% 1:3),
          all(x$MODUL1_F_8 %in% c(6, 11:15)), all(x$MODUL1_F_9 %in% c(6, 11:15)),
          all(x$MODUL1_F_14 %in% c(222, 134, 135, 12)), all(x$MODUL2_F_2 %in% 1:6), all(x$MODUL1_F_10 %in% c(1:3, 5, 6)),
          all(x$FE030 %in% 0:10), all(x$HE040 %in% 1:6), all(x$HE090 %in% 1:2), all(x$HE110 %in% 1:2),
          all(x$HE100 %in% 1:2), all(unlist(x[, c("FY020", "FY030", "FY060", "FY070", "FY080")]) %in% 1:3),
          all(x$FS020 %in% 1:2), all(x$FS030 %in% 1:3), all(x$FB100 %in% 1:4), all(x$FK090 %in% 1:2),
          all(x$gelir_dilim5 %in% 1:5), all(eksik == 0),
          all(is.na(x$MODUL1_F_2) <= (x$FS050 == 3)), all(x$MODUL1_F_2 %in% c(6:10, NA)))

x$w <- x$FB030
x$id <- x$hane_kimlik
x$alone <- as.integer(x$hane_buyuklugu == 1)
x$no <- as.integer(x$FY050 != 1)
x$fruit <- as.integer(x$MODUL1_F_8 %in% c(11, 12))
x$veg <- as.integer(x$MODUL1_F_9 %in% c(11, 12))
x$both <- x$fruit * x$veg
x$strict <- as.integer(x$MODUL1_F_8 %in% c(6, 14, 15) & x$MODUL1_F_9 %in% c(6, 14, 15))
x$both_infrequent <- x$strict
stopifnot(all(x$fruit == x$gunluk_meyve), all(x$veg == x$gunluk_sebze))
x$profile <- factor(1 + x$no + 2 * x$alone, 1:4, c("shared_yes", "shared_no", "alone_yes", "alone_no"))
x$reason <- factor(x$FY050, 1:3, c("yes", "no_financial", "no_other"))
x$meet <- factor(x$no, 0:1, c("yes", "no"))
x$living <- factor(x$alone, 0:1, c("shared", "alone"))
x$edu <- cut(x$FE030, breaks = c(-1, 1, 3, 4, 6, 10), labels = FALSE)
x$mar <- factor(ifelse(x$FB100 == 1, "married", ifelse(x$FB100 == 3, "widowed", "other")))
x$size <- factor(pmin(x$hane_buyuklugu, 4))
x$depr <- rowSums(x[, c("FY020", "FY030", "FY060", "FY070", "FY080")] == 2)
x$strain <- factor(pmin(x$HE040, 4))
x$walk <- factor(ifelse(x$MODUL1_F_14 == 222, "none", ifelse(x$MODUL1_F_14 == 134, "some", "major")),
                 levels = c("none", "some", "major"))
x$homebound <- factor(as.integer(x$MODUL2_F_2 == 6), 0:1, c("goes_out", "does_not"))
x$tobacco <- factor(ifelse(x$MODUL1_F_10 == 6, "none", ifelse(x$MODUL1_F_10 == 1, "daily", "less_than_daily")),
                    levels = c("none", "less_than_daily", "daily"))
x$sexmeet <- factor(paste(ifelse(x$FK090 == 2, "women", "men"), x$meet, sep = "_"),
                    levels = c("women_yes", "women_no", "men_yes", "men_no"))
gq <- quantile(x$goreli_esdeger_gelir, c(.01, .99), names = FALSE)
x$lgel <- log2(pmin(pmax(x$goreli_esdeger_gelir, gq[1]), gq[2]))
x$gp_visit <- as.integer(!is.na(x$MODUL1_F_2) & x$MODUL1_F_2 %in% 7:10)
x$gp_visit_hi <- as.integer(is.na(x$MODUL1_F_2) | x$MODUL1_F_2 %in% 7:10)
x$below <- 1L - x$both
shared <- droplevels(subset(x, alone == 0))
stopifnot(nrow(shared) == 7417)

tabs <- function(d, by, response = "both") {
  do.call(rbind, lapply(split(d, d[[by]]), function(v) {
    y <- v[[response]]
    pr <- weighted.mean(y, v$w)
    se <- sqrt(cluster_cov(v$w * (y - pr) / sum(v$w), v$id)[1, 1])
    data.frame(group = as.character(v[[by]][1]), n = nrow(v), households = length(unique(v$id)),
               events = sum(y), pct = 100 * pr, se = 100 * se, lo = 100 * (pr - qnorm(.975) * se),
               hi = 100 * (pr + qnorm(.975) * se), weighted_events = sum(v$w * y))
  }))
}

adim("Plan dosyaları 01–23")
context <- do.call(rbind, lapply(2023:2025, function(yr) {
  a <- subset(z3, yil == yr & no == 1)
  pr <- weighted.mean(a$alone == 0, a$w)
  se <- sqrt(cluster_cov(a$w * ((a$alone == 0) - pr) / sum(a$w), a$id)[1, 1])
  data.frame(year = yr, all_65 = sum(z3$yil == yr), n = nrow(a), households = length(unique(a$id)),
             events = sum(a$alone == 0), pct = 100 * pr, se = 100 * se,
             lo = 100 * (pr - qnorm(.975) * se), hi = 100 * (pr + qnorm(.975) * se))
}))
yaz(context, "01_living_with_others_among_no_monthly_meeting")
d02 <- yaz(tabs(x, "profile"), "02_profiles_raw")
yaz(tabs(x, "reason"), "03_reasons_all_raw", den)
d04 <- yaz(tabs(shared, "reason"), "04_reasons_shared_raw")

core <- c("splines::ns(FK070, df = 4)", "factor(FK090)", "factor(edu)",
          "factor(gelir_dilim5)", "factor(HB030)", "factor(FS020)", "factor(FS030)")
adj <- c(core, "mar", "size")
extra <- c(adj, "strain", "factor(pmin(depr, 3))", "walk")
all_items <- c(adj, "strain", "walk", "factor(FY020)", "factor(FY030)", "factor(FY060)",
               "factor(FY070)", "factor(FY080)")
fully <- c(all_items, "factor(HE090)")
C1 <- rbind(no_minus_yes = c(-1, 1))
Cr <- rbind(financial_minus_yes = c(-1, 1, 0), other_minus_yes = c(-1, 0, 1),
            financial_minus_other = c(0, 1, -1))
Cp <- rbind(shared_no_minus_shared_yes = c(-1, 1, 0, 0),
            alone_no_minus_alone_yes = c(0, 0, -1, 1),
            shared_no_minus_alone_yes = c(0, 1, -1, 0),
            interaction_alone_minus_shared = c(1, -1, -1, 1))

main <- fit_margins(shared, "meet", adj)
yaz(main$tab, "05_main_standardized")
d06 <- yaz(contr(main, C1, FALSE), "06_main_difference")
yaz(d06, "fig2_primary", fv)
m2 <- fit_margins(shared, "reason", adj)
m2s <- fit_margins(shared, "reason", extra)
yaz(m2$tab, "07_reason_standardized")
d08 <- yaz(rbind(data.frame(model = "main", global(m2, Cr[1:2, ])),
                 data.frame(model = "extended", global(m2s, Cr[1:2, ]))), "08_reason_omnibus")
d09 <- yaz(rbind(data.frame(model = "main", contr(m2, Cr)),
                 data.frame(model = "extended", contr(m2s, Cr))), "09_reason_posthoc")
m3 <- fit_margins(x, "profile", core)
yaz(m3$tab, "10_four_profiles_standardized")
d11 <- yaz(contr(m3, Cp), "11_four_profiles_contrasts")
d12 <- yaz(rbind(
  data.frame(model = "unadjusted", contr(fit_margins(shared, "meet", character(0)), C1, FALSE)),
  data.frame(model = "minimal", contr(fit_margins(shared, "meet", core[1:5]), C1, FALSE)),
  data.frame(model = "extended", contr(fit_margins(shared, "meet", extra), C1, FALSE)),
  data.frame(model = "extended_no_activity_item", contr(fit_margins(shared, "meet",
    c(adj, "strain", "walk", "factor(FY020)", "factor(FY030)", "factor(FY070)", "factor(FY080)")), C1, FALSE)),
  data.frame(model = "alternative_both_le_3_per_week",
             contr(fit_margins(shared, "meet", adj, "strict"), C1, FALSE))), "12_sensitivity")
components <- do.call(rbind, lapply(c("fruit", "veg"), function(j)
  data.frame(outcome = j, contr(fit_margins(shared, "meet", adj, j), C1, FALSE))))
components$p_holm <- p.adjust(components$p, "holm")
d13 <- yaz(components, "13_food_components")
m_items <- fit_margins(shared, "meet", all_items)
only_two <- droplevels(subset(shared, hane_buyuklugu == 2))
multi <- droplevels(subset(shared, hane_buyuklugu >= 3))
d14 <- yaz(rbind(
  data.frame(model = "all_personal_items", contr(m_items, C1, FALSE)),
  data.frame(model = "income_spline", contr(fit_margins(shared, "meet",
    c(setdiff(adj, "factor(gelir_dilim5)"), "splines::ns(asinh(esdeger_gelir / 1000), df = 4)")), C1, FALSE)),
  data.frame(model = "two_people", contr(fit_margins(only_two, "meet", c(core, "mar")), C1, FALSE)),
  data.frame(model = "three_plus", contr(fit_margins(multi, "meet", adj), C1, FALSE)),
  data.frame(model = "tobacco", contr(fit_margins(shared, "meet", c(adj, "tobacco")), C1, FALSE))), "14_additional_sensitivity")
tutun_hucre <- table(shared$tobacco, shared$meet)
stopifnot(min(tutun_hucre) >= 20)
yaz(data.frame(tobacco = rownames(tutun_hucre), gets_together = tutun_hucre[, "yes"], does_not = tutun_hucre[, "no"]),
    "tutun_hucreleri", den)
m_full_reason <- fit_margins(shared, "reason", all_items)
yaz(contr(m_full_reason, Cr), "15_reasons_all_personal_items")
shared$wn <- shared$w / mean(shared$w)
ps <- glm(reformulate(adj, "no"), data = shared, weights = wn, family = quasibinomial())
stopifnot(ps$converged)
shared$pr <- predict(ps, type = "response")
yaz(do.call(rbind, lapply(split(shared, shared$no), function(v)
  data.frame(no_meeting = v$no[1], n = nrow(v), households = length(unique(v$id)),
             kish_weight_n = sum(v$w)^2 / sum(v$w^2),
             p01 = unname(quantile(v$pr, .01)), median = median(v$pr),
             p99 = unname(quantile(v$pr, .99)),
             pct_outside = 100 * weighted.mean(v$pr < .05 | v$pr > .95, v$w)))), "16_support")
yaz(data.frame(population = c("all", "shared", "alone"),
               people = c(nrow(x), nrow(shared), sum(x$alone)),
               households = c(length(unique(x$id)), length(unique(shared$id)), sum(x$alone))), "17_flow")
one <- droplevels(shared[as.integer(n65[as.character(shared$id)]) == 1, ])
wid <- droplevels(subset(x, FB100 == 3))
stopifnot(nrow(one) == 2808, nrow(wid) == 2771, nrow(z0) == 9018, sum(z0$f_kayit == 0) == 20, length(n65) == 6698)
d19 <- yaz(rbind(
  data.frame(model = "one_older_person", contr(fit_margins(one, "meet", adj), C1, FALSE)),
  data.frame(model = "one_older_person_items", contr(fit_margins(one, "meet", all_items), C1, FALSE))),
  "19_one_older_person")
d20 <- yaz(rbind(
  data.frame(model = "widowed_core", contr(fit_margins(wid, "profile", core), Cp)),
  data.frame(model = "widowed_items", contr(fit_margins(wid, "profile", setdiff(all_items, c("mar", "size"))), Cp))),
  "20_widowed_profiles")
yaz(global(m_full_reason, Cr[1:2, , drop = FALSE]), "21_reason_full_omnibus")
yaz(rbind(data.frame(model = "count", m2s$tab), data.frame(model = "items", m_full_reason$tab)),
    "22_reason_alternative_margins")
yaz(data.frame(stage = c("roster_65plus", "individual_record_65plus", "sharing_home"),
               n = c(nrow(z0), nrow(x), nrow(shared)),
               households = c(length(n65), length(unique(x$id)), length(unique(shared$id)))),
    "23_eligibility")

adim("Doğrulama kapısı")
k <- function(kapi, beklenen, bulunan, tol = 0) data.frame(kapi = kapi, beklenen = beklenen, bulunan = bulunan,
                                                           tolerans = tol, tutuyor = abs(bulunan - beklenen) <= tol + 1e-9)
r2 <- function(v) round(v, 4)
p02 <- setNames(d02$n, d02$group)
e02 <- setNames(d02$events, d02$group)
w02 <- setNames(d02$pct, d02$group)
s10 <- setNames(m3$tab$pct, m3$tab$group)
r07 <- setNames(m2$tab$pct, m2$tab$group)
k09 <- subset(d09, model == "main")
k11 <- d11
fr <- read.csv(file.path(sonuc, "14_additional_sensitivity.csv"))
kapi <- rbind(
  k("roster_65plus_people", 9018, nrow(z0)), k("roster_65plus_households", 6698, length(n65)),
  k("individual_people", 8998, nrow(x)), k("individual_households", 6682, length(unique(x$id))),
  k("shared_people", 7417, nrow(shared)), k("shared_households", 5101, length(unique(shared$id))),
  k("alone_people", 1581, sum(x$alone)),
  k("shared_FY050_1", 5232, sum(shared$FY050 == 1)), k("shared_FY050_2", 597, sum(shared$FY050 == 2)),
  k("shared_FY050_3", 1588, sum(shared$FY050 == 3)),
  k("profile_n_shared_yes", 5232, p02[["shared_yes"]]), k("profile_n_shared_no", 2185, p02[["shared_no"]]),
  k("profile_n_alone_yes", 1131, p02[["alone_yes"]]), k("profile_n_alone_no", 450, p02[["alone_no"]]),
  k("profile_events_shared_yes", 2081, e02[["shared_yes"]]), k("profile_events_shared_no", 540, e02[["shared_no"]]),
  k("profile_events_alone_yes", 453, e02[["alone_yes"]]), k("profile_events_alone_no", 104, e02[["alone_no"]]),
  k("profile_raw_shared_yes", 40.32, w02[["shared_yes"]], .01), k("profile_raw_shared_no", 24.93, w02[["shared_no"]], .01),
  k("profile_raw_alone_yes", 41.96, w02[["alone_yes"]], .01), k("profile_raw_alone_no", 23.26, w02[["alone_no"]], .01),
  k("profile_std_shared_yes", 40.20, s10[["shared_yes"]], .01), k("profile_std_shared_no", 26.66, s10[["shared_no"]], .01),
  k("profile_std_alone_yes", 39.23, s10[["alone_yes"]], .01), k("profile_std_alone_no", 24.34, s10[["alone_no"]], .01),
  k("main_yes", 39.57, 100 * main$est[1], .01), k("main_no", 26.56, 100 * main$est[2], .01),
  k("main_diff", -13.02, d06$diff_pp, .01), k("main_se", 1.70, d06$se_pp, .01),
  k("main_lo", -16.35, d06$lo, .01), k("main_hi", -9.69, d06$hi, .01),
  k("items_diff", -7.47, fr$diff_pp[fr$model == "all_personal_items"], .01),
  k("items_lo", -11.32, fr$lo[fr$model == "all_personal_items"], .01),
  k("items_hi", -3.62, fr$hi[fr$model == "all_personal_items"], .01),
  k("reason_std_yes", 39.58, r07[["yes"]], .01), k("reason_std_financial", 22.13, r07[["no_financial"]], .01),
  k("reason_std_other", 27.82, r07[["no_other"]], .01),
  k("reason_wald", 66.80, d08$chisq[d08$model == "main"], .01),
  k("reason_fin_yes", -17.45, k09$diff_pp[1], .01), k("reason_oth_yes", -11.76, k09$diff_pp[2], .01),
  k("reason_fin_oth", -5.69, k09$diff_pp[3], .01), k("reason_fin_oth_lo", -11.42, k09$lo[3], .01),
  k("reason_fin_oth_hi", 0.03, k09$hi[3], .01),
  k("profile_c1", -13.54, k11$diff_pp[1], .01), k("profile_c2", -14.89, k11$diff_pp[2], .01),
  k("profile_c3", -12.56, k11$diff_pp[3], .01), k("profile_c4", -1.35, k11$diff_pp[4], .01),
  k("profile_c4_lo", -7.59, k11$lo[4], .01), k("profile_c4_hi", 4.89, k11$hi[4], .01),
  k("fruit", -12.37, d13$diff_pp[1], .01), k("veg", -13.40, d13$diff_pp[2], .01),
  k("strict", 10.13, d12$diff_pp[d12$model == "alternative_both_le_3_per_week"], .01),
  k("two_people", -13.90, fr$diff_pp[fr$model == "two_people"], .01),
  k("three_plus", -11.77, fr$diff_pp[fr$model == "three_plus"], .01),
  k("one_older_n", 2808, nrow(one)), k("one_older", -14.94, d19$diff_pp[1], .01),
  k("one_older_items", -9.99, d19$diff_pp[2], .01),
  k("widowed_n", 2771, nrow(wid)), k("widowed_core_c3", -16.16, d20$diff_pp[d20$model == "widowed_core"][3], .01),
  k("widowed_items_c3", -10.39, d20$diff_pp[d20$model == "widowed_items"][3], .01),
  k("no_meeting_living_with_others", 78.77, context$pct[context$year == 2025], .01),
  k("no_meeting_living_with_others_lo", 76.71, context$lo[context$year == 2025], .01),
  k("no_meeting_living_with_others_hi", 80.83, context$hi[context$year == 2025], .01),
  k("individual_2023", 8242, yillar[1]), k("individual_2024", 8809, yillar[2]))
kapi$bulunan <- r2(kapi$bulunan)
yaz(kapi, "kapi", den)
if (!all(kapi$tutuyor)) {
  print(kapi[!kapi$tutuyor, ])
  stop("Doğrulama kapısı tutmadı.")
}
adim("Kapı tuttu: ", nrow(kapi), " satır")

d34 <- {
  o <- oran(x, as.integer(x$FY050 == 2))
  data.frame(item = "FY050 = 2, cannot afford", population = "aged 65 and over", o[, setdiff(names(o), "olay")],
             eurostat_pct = 7.3, eurostat_table = "ilc_mdes10a", difference_pp = o$pct - 7.3)
}
yaz(d34, "34_external_check")
adim("Dış kapı: ", round(d34$pct, 2), " / Eurostat 7.3")

adim("Tam ayarlı model (24)")
m_fully <- fit_margins(shared, "meet", fully)
m_fully_nopaid <- fit_margins(shared, "meet", setdiff(fully, "factor(FY060)"))
m_fully_reason <- fit_margins(shared, "reason", fully)
d24 <- rbind(
  data.frame(exposure = "meet", analysis = "primary_model", contr(main, C1, FALSE)),
  data.frame(exposure = "meet", analysis = "hardship_and_walking_added", contr(m_items, C1, FALSE)),
  data.frame(exposure = "meet", analysis = "fully_adjusted_model", contr(m_fully, C1, FALSE)),
  data.frame(exposure = "meet", analysis = "fully_adjusted_without_paid_leisure", contr(m_fully_nopaid, C1, FALSE)),
  data.frame(exposure = "meet", analysis = "change_primary_to_fully_adjusted",
             degisim(main, m_fully, c(-1, 1), "no_minus_yes"), p_holm = NA_real_),
  data.frame(exposure = "meet", analysis = "change_primary_to_fully_adjusted_without_paid_leisure",
             degisim(main, m_fully_nopaid, c(-1, 1), "no_minus_yes"), p_holm = NA_real_),
  data.frame(exposure = "reason", analysis = "fully_adjusted_model", contr(m_fully_reason, Cr)))
d24$pct_yes <- c(100 * main$est[1], 100 * m_items$est[1], 100 * m_fully$est[1], 100 * m_fully_nopaid$est[1], NA, NA, rep(NA, 3))
d24$pct_no <- c(100 * main$est[2], 100 * m_items$est[2], 100 * m_fully$est[2], 100 * m_fully_nopaid$est[2], NA, NA, rep(NA, 3))
yaz(d24, "24_fully_adjusted")
d24g <- yaz(rbind(data.frame(model = "primary_model", global(m2, Cr[1:2, ])),
                  data.frame(model = "fully_adjusted_model", global(m_fully_reason, Cr[1:2, ]))),
            "24_fully_adjusted_reason_omnibus")
yaz(rbind(data.frame(model = "fully_adjusted_model", exposure = "meet", m_fully$tab),
          data.frame(model = "fully_adjusted_model", exposure = "reason", m_fully_reason$tab)),
    "24_fully_adjusted_standardized")

adim("Yaşam düzeni farkları (25)")
Cl <- rbind(alone_yes_minus_shared_yes = c(-1, 0, 1, 0),
            alone_no_minus_shared_no = c(0, -1, 0, 1),
            average_alone_minus_shared = c(-.5, -.5, .5, .5))
d25 <- yaz(contr(m3, Cl, FALSE), "25_living_arrangement_differences")

adim("Kadın ve erkek (31)")
m_sex <- fit_margins(shared, "sexmeet", setdiff(adj, "factor(FK090)"))
m_sex_f <- fit_margins(shared, "sexmeet", setdiff(fully, "factor(FK090)"))
Cs <- rbind(women_no_minus_yes = c(-1, 1, 0, 0), men_no_minus_yes = c(0, 0, -1, 1),
            women_minus_men_difference = c(-1, 1, 1, -1))
d31 <- yaz(rbind(data.frame(model = "primary_model", contr(m_sex, Cs, FALSE)),
                 data.frame(model = "fully_adjusted_model", contr(m_sex_f, Cs, FALSE))), "31_women_and_men")
yaz(rbind(data.frame(model = "primary_model", m_sex$tab, n = as.vector(table(shared$sexmeet))),
          data.frame(model = "fully_adjusted_model", m_sex_f$tab, n = as.vector(table(shared$sexmeet)))),
    "31_women_and_men_standardized")

adim("Eşlerden oluşan haneler (30)")
z25 <- subset(z, yil == 2025)
es <- merge(shared[, c("fert_kimlik", "hane_kimlik", "FERT_ID", "FK240", "HB050", "hane_buyuklugu")],
            z25[, c("hane_kimlik", "FERT_ID", "FK240")], by.x = c("hane_kimlik", "FK240"),
            by.y = c("hane_kimlik", "FERT_ID"), all.x = TRUE, suffixes = c("", "_es"))
es$karsilikli <- !is.na(es$FK240) & !is.na(es$FK240_es) & es$FK240_es == es$FERT_ID
cift_kimlik <- es$fert_kimlik[es$HB050 == 21 & es$karsilikli & es$hane_buyuklugu == 2]
cpl <- droplevels(subset(shared, fert_kimlik %in% cift_kimlik))
d30_akis <- data.frame(step = c("HB050_21_among_living_with_others", "mutual_spouse_link_and_two_members"),
                       n = c(sum(shared$HB050 == 21), nrow(cpl)),
                       households = c(length(unique(shared$id[shared$HB050 == 21])), length(unique(cpl$id))))
m_cpl <- fit_margins(cpl, "meet", setdiff(adj, c("mar", "size")))
m_cpl_f <- fit_margins(cpl, "meet", setdiff(fully, c("mar", "size")))
d30 <- yaz(rbind(data.frame(model = "primary_model", n = nrow(cpl), households = length(unique(cpl$id)),
                            contr(m_cpl, C1, FALSE)),
                 data.frame(model = "fully_adjusted_model", n = nrow(cpl), households = length(unique(cpl$id)),
                            contr(m_cpl_f, C1, FALSE))), "30_couple_households")
yaz(d30_akis, "30_couple_households_flow")

adim("Altı kişisel madde (33)")
d33 <- do.call(rbind, lapply(c("FY020", "FY030", "FY050", "FY060", "FY070", "FY080"), function(v) {
  d <- shared
  d$item <- factor(as.integer(d[[v]] != 1), 0:1, c("yes", "no"))
  m <- fit_margins(d, "item", adj)
  o <- oran(d, as.integer(d[[v]] != 1))
  data.frame(item = v, n_no = sum(d[[v]] != 1), pct_no = o$pct,
             pct_if_yes = 100 * m$est[1], pct_if_no = 100 * m$est[2], contr(m, C1, FALSE))
}))
yaz(d33, "33_six_personal_items")
yaz(d33, "figS_six_items", fv)

adim("Seçim hesabı (26) ve hekimle temas (27)")
secimler <- list(alone = x$alone, no_meeting = x$no, alone_or_no_meeting = pmax(x$alone, x$no),
                 everyone = rep(1L, nrow(x)))
d26 <- do.call(rbind, lapply(c(below = "below", strict = "strict"), function(o)
  do.call(rbind, lapply(names(secimler), function(s)
    data.frame(criterion = o, asked = s, secim(x, secimler[[s]], x[[o]]))))))
d26$fark_p[d26$asked == "everyone"] <- NA
yaz(d26, "26_who_is_asked")
d26b <- rbind(
  data.frame(quantity = "no_meeting_among_living_with_others", oran(x, x$no, 1 - x$alone)),
  data.frame(quantity = "no_meeting_among_living_alone", oran(x, x$no, x$alone)),
  data.frame(quantity = "below_criterion_all", oran(x, x$below)),
  data.frame(quantity = "strict_criterion_all", oran(x, x$strict)),
  data.frame(quantity = "living_with_others_among_no_meeting", oran(x, 1 - x$alone, x$no)))
yaz(d26b, "26_who_is_asked_context")

d27 <- do.call(rbind, lapply(c(below = "below", strict = "strict"), function(o) {
  g <- (1 - x$alone) * x[[o]]
  ziyaret <- x$gp_visit
  rbind(
    data.frame(criterion = o, quantity = "gp_visit_among_living_with_others_below", bound = "missing_as_no",
               oran(x, x$gp_visit, g), missing_gp_item = sum(is.na(x$MODUL1_F_2) & g == 1)),
    data.frame(criterion = o, quantity = "gp_visit_among_living_with_others_below", bound = "missing_as_yes",
               oran(x, x$gp_visit_hi, g), missing_gp_item = sum(is.na(x$MODUL1_F_2) & g == 1)),
    data.frame(criterion = o, quantity = "living_with_others_below_per_100_gp_visitors", bound = "missing_as_no",
               oran(x, g, ziyaret), missing_gp_item = NA),
    data.frame(criterion = o, quantity = "meeting_monthly_among_living_with_others_below_gp_visitors", bound = "missing_as_no",
               oran(x, 1 - x$no, g * ziyaret), missing_gp_item = NA))
}))
yaz(d27, "27_gp_contact")

adim("BKİ ≤ 22 (28) ve engel profili (29)")
xb <- subset(x, bki_supheli == 0)
xb$bmi22 <- as.integer(xb$bki <= 22)
d28 <- rbind(
  data.frame(group = "below_criterion", oran(xb, xb$bmi22, xb$below)),
  data.frame(group = "strict_criterion", oran(xb, xb$bmi22, xb$strict)),
  data.frame(group = "no_meeting", oran(xb, xb$bmi22, xb$no)),
  data.frame(group = "everyone", oran(xb, xb$bmi22)))
d28$excluded_implausible_bmi <- sum(x$bki_supheli == 1)
yaz(d28, "28_bmi_22_or_less_unmasked", den)
d28$excluded_implausible_bmi <- ifelse(d28$excluded_implausible_bmi < 20, "<20", as.character(d28$excluded_implausible_bmi))
yaz(d28[, setdiff(names(d28), c("n", "hane"))], "28_bmi_22_or_less")

engel <- list(walking_any_difficulty = as.integer(shared$walk != "none"),
              walking_major_difficulty = as.integer(shared$walk == "major"),
              homebound = as.integer(shared$homebound == "does_not"),
              activity_limitation = as.integer(shared$FS030 %in% 1:2),
              difficulty_making_ends_meet = as.integer(shared$HE040 %in% 1:2),
              cannot_afford_protein_meal = as.integer(shared$HE090 == 2))
d29 <- do.call(rbind, lapply(c("all", "below"), function(alt)
  do.call(rbind, lapply(levels(shared$reason), function(r)
    do.call(rbind, lapply(names(engel), function(e) {
      payda <- as.integer(shared$reason == r) * if (alt == "all") 1L else shared$below
      data.frame(subset = alt, reason = r, barrier = e, oran(shared, engel[[e]], payda))
    }))))))
d29$suppressed <- d29$olay < 20 | (d29$n - d29$olay) < 20
d29$complementary <- FALSE
for (k in split(seq_len(nrow(d29)), paste(d29$subset, d29$barrier))) {
  hayir <- k[d29$reason[k] != "yes"]
  if (sum(d29$suppressed[hayir]) == 1) {
    d29$complementary[hayir] <- !d29$suppressed[hayir]
    d29$suppressed[hayir] <- TRUE
  }
}
yaz(d29, "29_barrier_profile_unmasked", den)
d29$flag_20_49 <- !d29$suppressed & (d29$olay < 50 | (d29$n - d29$olay) < 50)
d29[d29$suppressed, c("olay", "pct", "se", "lo", "hi")] <- NA
yaz(d29[, setdiff(names(d29), c("n", "hane", "olay"))], "29_barrier_profile")
yaz(d29, "figS_barriers", fv)

adim("Beş bloklu model (35)")
bloklar <- list(
  person = c("splines::ns(FK070, df = 4)", "factor(FK090)", "factor(edu)", "factor(HB030)"),
  health = c("factor(FS020)", "factor(FS030)", "walk", "homebound"),
  hardship = c("factor(gelir_dilim5)", "strain", "factor(HE110)", "factor(FY020)", "factor(FY030)", "factor(FY070)"),
  meal = "factor(HE090)",
  living = "living",
  meeting = "meet")
basamak_dizisi <- function(bl) {
  adimlar <- Reduce(c, bl[1:5], accumulate = TRUE)
  c(list(fit_margins(x, "meet", character(0))), lapply(adimlar, function(r) fit_margins(x, "meet", r)))
}
varyant <- list(
  main = bloklar,
  without_homebound = within(bloklar, health <- setdiff(health, "homebound")),
  paid_leisure_added = within(bloklar, hardship <- c(hardship, "factor(FY060)")),
  wide_hardship = within(bloklar, hardship <- c(hardship, "factor(FY080)", "factor(HE100)")))
adim_adlari <- c("unadjusted", "person", "plus_health", "plus_hardship", "plus_meal", "plus_living")
basamaklar <- lapply(varyant, basamak_dizisi)
d35 <- do.call(rbind, lapply(names(basamaklar), function(v) {
  b <- basamaklar[[v]]
  rbind(do.call(rbind, lapply(seq_along(b), function(i)
          data.frame(variant = v, step = adim_adlari[i], pct_yes = 100 * b[[i]]$est[1], pct_no = 100 * b[[i]]$est[2],
                     contr(b[[i]], C1, FALSE)))),
        data.frame(variant = v, step = "change_last_minus_unadjusted", pct_yes = NA, pct_no = NA,
                   degisim(b[[1]], b[[6]], c(-1, 1), "no_minus_yes"), p_holm = NA_real_))
}))
yaz(d35, "35_meeting_difference_by_step")
yaz(subset(d35, variant == "main"), "fig3_steps", fv)
m_last <- basamaklar$main[[6]]

adim("Blokların payı (36)")
sapma <- function(y, p, w) -2 * sum(w * (y * log(p) + (1 - y) * log1p(-p)))
auc <- function(p, y, w) {
  g <- rowsum(cbind(w * y, w * (1 - y)), p)
  sum(g[, 1] * (cumsum(g[, 2]) - g[, 2] / 2)) / (sum(g[, 1]) * sum(g[, 2]))
}
uydur <- function(X, y, w) {
  b <- c(qlogis(weighted.mean(y, w)), numeric(ncol(X) - 1))
  for (i in 1:40) {
    p <- plogis(drop(X %*% b))
    adim_b <- drop(solve(crossprod(X, X * (w * p * (1 - p))), crossprod(X, w * (y - p))))
    b <- b + adim_b
    if (max(abs(adim_b)) < 1e-8) return(b)
  }
  stop("Model yakınsamadı.")
}
blok_katki <- function(X, blok, y, w, hane, kat) {
  adlar <- names(bloklar)
  setler <- c(list(full = adlar), setNames(lapply(adlar, identity), paste0("first_", adlar)),
              setNames(lapply(adlar, function(b) setdiff(adlar, b)), paste0("last_", adlar)))
  tahmin <- matrix(NA_real_, nrow(X), length(setler), dimnames = list(NULL, names(setler)))
  bos <- numeric(nrow(X))
  for (k in sort(unique(kat))) {
    ic <- kat[hane] != k
    bos[!ic] <- weighted.mean(y[ic], w[ic])
    for (s in names(setler)) {
      j <- blok == "intercept" | blok %in% setler[[s]]
      tahmin[!ic, s] <- plogis(drop(X[!ic, j, drop = FALSE] %*% uydur(X[ic, j, drop = FALSE], y[ic], w[ic])))
    }
  }
  d0 <- sapma(y, bos, w)
  r2 <- 100 * (1 - apply(tahmin, 2, sapma, y = y, w = w) / d0)
  a <- 100 * apply(tahmin, 2, auc, y = y, w = w)
  ilk <- paste0("first_", adlar)
  son <- paste0("last_", adlar)
  data.frame(block = adlar, r2_first = r2[ilk], r2_last = r2["full"] - r2[son], r2_full = r2["full"],
             auc_first = a[ilk], auc_last = a["full"] - a[son], auc_full = a["full"], row.names = NULL)
}
blok_aralik <- function(X, blok, y, w, hane, kat, B = 1000, tohum = 20261222, akis = 14, isci = 14) {
  H <- max(hane)
  eski <- if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) get(".Random.seed", envir = globalenv()) else NULL
  RNGkind("L'Ecuyer-CMRG")
  set.seed(tohum)
  tohumlar <- vector("list", akis)
  tohumlar[[1]] <- .Random.seed
  for (k in seq_len(akis - 1)) tohumlar[[k + 1]] <- parallel::nextRNGStream(tohumlar[[k]])
  if (is.null(eski)) rm(".Random.seed", envir = globalenv()) else assign(".Random.seed", eski, envir = globalenv())
  parcalar <- parallel::splitIndices(B, akis)
  kume <- parallel::makePSOCKcluster(min(isci, akis), master = "127.0.0.1")
  on.exit(parallel::stopCluster(kume))
  parallel::clusterExport(kume, c("bloklar", "uydur", "sapma", "auc", "blok_katki"))
  parallel::clusterExport(kume, c("X", "blok", "y", "w", "hane", "kat", "H", "tohumlar", "parcalar"), envir = environment())
  is <- function(k) {
    assign(".Random.seed", tohumlar[[k]], envir = globalenv())
    lapply(parcalar[[k]], function(i) {
      say <- tabulate(sample.int(H, replace = TRUE), H)[hane]
      j <- say > 0
      tryCatch(blok_katki(X[j, ], blok, y[j], (w * say)[j], hane[j], kat), error = function(e) NULL)
    })
  }
  environment(is) <- globalenv()
  do.call(c, parallel::parLapply(kume, seq_len(akis), is))
}
X <- model.matrix(reformulate(unlist(bloklar)), x)
blok <- c("intercept", rep(names(bloklar), lengths(bloklar)))[attr(X, "assign") + 1]
hane <- match(x$id, unique(x$id))
wb <- x$w / mean(x$w)
set.seed(20261222)
bolunmeler <- replicate(20, sample(rep_len(1:10, max(hane))), simplify = FALSE)
paylar <- onbellek("blok_paylari_20_bolunme", lapply(bolunmeler, function(kk) blok_katki(X, blok, x$both, wb, hane, kk)))
adim(if (file.exists(file.path(onb, "blok_paylari_bootstrap_1000.rds")) && !yeniden) "Blok bootstrap'ı önbellekten okunuyor" else paste0("Blok bootstrap'ı başlıyor: 1000 tekrar, 14 rastgele sayı akışı, ", min(isci, 14), " işçi"))
aralik <- onbellek("blok_paylari_bootstrap_1000", blok_aralik(X, blok, x$both, wb, hane, bolunmeler[[1]], B = 1000, isci = isci))
basarisiz <- sum(vapply(aralik, is.null, logical(1)))
aralik <- Filter(Negate(is.null), aralik)
adim("Blok bootstrap'ı bitti, başarısız tekrar: ", basarisiz)
ort <- Reduce(`+`, lapply(paylar, function(p) as.matrix(p[, -1]))) / length(paylar)
bolunme_sd <- apply(simplify2array(lapply(paylar, function(p) as.matrix(p[, -1]))), 1:2, sd)
bs <- simplify2array(lapply(aralik, function(p) as.matrix(p[, -1])))
d36 <- data.frame(block = names(bloklar), ort, row.names = NULL)
for (s in c("r2_first", "r2_last", "auc_first", "auc_last")) {
  d36[[paste0(s, "_lo")]] <- apply(bs[, s, ], 1, quantile, .025, names = FALSE)
  d36[[paste0(s, "_hi")]] <- apply(bs[, s, ], 1, quantile, .975, names = FALSE)
  d36[[paste0(s, "_split_sd")]] <- bolunme_sd[, s]
  d36[[paste0(s, "_point_pctile")]] <- 100 * rowMeans(bs[, s, ] < ort[, s])
}
d36$r2_full_lo <- quantile(bs[1, "r2_full", ], .025, names = FALSE)
d36$r2_full_hi <- quantile(bs[1, "r2_full", ], .975, names = FALSE)
d36$auc_full_lo <- quantile(bs[1, "auc_full", ], .025, names = FALSE)
d36$auc_full_hi <- quantile(bs[1, "auc_full", ], .975, names = FALSE)
d36$r2_full_split_sd <- bolunme_sd[1, "r2_full"]
d36$r2_full_point_pctile <- 100 * mean(bs[1, "r2_full", ] < ort[1, "r2_full"])
d36$bootstrap_replicates <- length(aralik)
d36$bootstrap_failed <- basarisiz
yaz(d36, "36_block_shares")
yaz(d36, "fig3_blocks", fv)

adim("Son modeldeki değişkenler (37)")
uydur_glm <- function(d, rhs, response = "both") {
  d$wn <- d$w / mean(d$w)
  fit <- glm(reformulate(rhs, response), data = d, weights = wn, family = quasibinomial(), x = TRUE, y = TRUE,
             control = glm.control(epsilon = 1e-10, maxit = 80))
  stopifnot(fit$converged, !anyNA(coef(fit)))
  X <- fit$x
  mu <- fitted(fit)
  ib <- (X * (d$wn * (fit$y - mu))) %*% solve(crossprod(X, X * (d$wn * mu * (1 - mu))))
  list(fit = fit, ib = ib, wn = d$wn, d = d)
}
std_fark <- function(u, a, b, ad) {
  tahmin <- function(ayar) {
    yeni <- u$d
    for (v in names(ayar)) yeni[[v]] <- if (is.factor(u$d[[v]])) factor(rep(ayar[[v]], nrow(yeni)), levels = levels(u$d[[v]])) else rep(ayar[[v]], nrow(yeni))
    tt <- delete.response(terms(u$fit))
    Xj <- model.matrix(tt, model.frame(tt, yeni, xlev = u$fit$xlevels), contrasts.arg = u$fit$contrasts)
    stopifnot(identical(colnames(Xj), colnames(u$fit$x)))
    pj <- plogis(drop(Xj %*% coef(u$fit)))
    e <- weighted.mean(pj, u$wn)
    list(e = e, inf = u$wn * (pj - e) / sum(u$wn) + drop(u$ib %*% (colSums(Xj * (u$wn * pj * (1 - pj))) / sum(u$wn))))
  }
  pa <- tahmin(a)
  pb <- tahmin(b)
  data.frame(satir(ad, pb$e - pa$e, sqrt(cluster_cov(pb$inf - pa$inf, u$d$id)[1, 1])), pct_reference = 100 * pa$e, pct_level = 100 * pb$e)
}
u_last <- uydur_glm(x, unlist(bloklar))
karsilastirmalar <- list(
  list("age_76_vs_68", list(FK070 = 68), list(FK070 = 76)),
  list("women_vs_men", list(FK090 = 1), list(FK090 = 2)),
  list("education_lowest_vs_highest", list(edu = 5), list(edu = 1)),
  list("income_lowest_vs_highest_fifth", list(gelir_dilim5 = 5), list(gelir_dilim5 = 1)),
  list("chronic_disease_yes_vs_no", list(FS020 = 2), list(FS020 = 1)),
  list("activity_limitation_severe_vs_none", list(FS030 = 3), list(FS030 = 1)),
  list("activity_limitation_some_vs_none", list(FS030 = 3), list(FS030 = 2)),
  list("walking_some_vs_none", list(walk = "none"), list(walk = "some")),
  list("walking_major_vs_none", list(walk = "none"), list(walk = "major")),
  list("homebound_vs_goes_out", list(homebound = "goes_out"), list(homebound = "does_not")),
  list("ends_meet_very_difficult_vs_easy", list(strain = "4"), list(strain = "1")),
  list("ends_meet_difficult_vs_easy", list(strain = "4"), list(strain = "2")),
  list("ends_meet_somewhat_difficult_vs_easy", list(strain = "4"), list(strain = "3")),
  list("cannot_heat_home_vs_can", list(HE110 = 1), list(HE110 = 2)),
  list("clothes_cannot_afford_vs_yes", list(FY020 = 1), list(FY020 = 2)),
  list("clothes_other_reason_vs_yes", list(FY020 = 1), list(FY020 = 3)),
  list("shoes_cannot_afford_vs_yes", list(FY030 = 1), list(FY030 = 2)),
  list("shoes_other_reason_vs_yes", list(FY030 = 1), list(FY030 = 3)),
  list("pocket_money_cannot_afford_vs_yes", list(FY070 = 1), list(FY070 = 2)),
  list("pocket_money_other_reason_vs_yes", list(FY070 = 1), list(FY070 = 3)),
  list("cannot_afford_protein_meal_vs_can", list(HE090 = 1), list(HE090 = 2)),
  list("living_alone_vs_with_others", list(living = "shared"), list(living = "alone")),
  list("no_meeting_vs_meeting", list(meet = "yes"), list(meet = "no")))
d37 <- do.call(rbind, lapply(karsilastirmalar, function(k) std_fark(u_last, k[[2]], k[[3]], k[[1]])))
stopifnot(abs(d37$diff_pp[d37$contrast == "no_meeting_vs_meeting"] - d35$diff_pp[d35$variant == "main" & d35$step == "plus_living"]) < 1e-6)
yaz(d37, "37_last_model_variables")

adim("Destek ve seyrek hücreler (38)")
hucre <- function(model, a, b, d) {
  t <- table(d[[a]], d[[b]])
  yer <- which(t == min(t), arr.ind = TRUE)[1, ]
  data.frame(model = model, variables = paste(a, b, sep = " x "), min_cell = min(t),
             cells_below_20 = sum(t < 20), cell_of_min = paste(rownames(t)[yer[1]], colnames(t)[yer[2]], sep = " / "))
}
d38a <- rbind(
  hucre("reason models", "reason", "FY060", shared), hucre("reason models", "reason", "FY020", shared),
  hucre("reason models", "reason", "FY030", shared), hucre("reason models", "reason", "FY070", shared),
  hucre("reason models", "reason", "FY080", shared), hucre("reason models", "reason", "HE090", shared),
  hucre("reason models", "reason", "strain", shared), hucre("reason models", "reason", "walk", shared),
  hucre("block model", "homebound", "meet", x), hucre("block model", "living", "mar", x),
  hucre("block model", "living", "meet", x), hucre("block model", "meet", "HE090", x),
  hucre("primary model", "meet", "size", shared), hucre("primary model", "meet", "mar", shared),
  hucre("primary model", "meet", "HB030", shared), hucre("primary model", "meet", "edu", shared),
  hucre("sex model", "sexmeet", "edu", shared), hucre("couple households", "meet", "edu", cpl))
uc <- function(ad, m, d) data.frame(model = ad, n = nrow(d),
                                     pct_fitted_outside_05_95 = 100 * weighted.mean(m$mu < .05 | m$mu > .95, d$w),
                                     min_fitted = min(m$mu), max_fitted = max(m$mu))
d38b <- rbind(uc("primary_model", main, shared), uc("fully_adjusted_model", m_fully, shared),
              uc("reason_primary", m2, shared), uc("reason_fully_adjusted", m_fully_reason, shared),
              uc("four_profiles", m3, x), uc("block_model_last_step", m_last, x),
              uc("sex_primary", m_sex, shared), uc("couple_households", m_cpl, cpl))
yaz(d38a, "38_support_cells_unmasked", den)
d38a$min_cell <- ifelse(d38a$min_cell < 20, "<20", as.character(d38a$min_cell))
yaz(d38a, "38_support_cells")
yaz(d38b, "38_support_fitted")

adim("Doğrusallık ve eğriler (40–42)")
spline_taban <- function(v, df = 4) {
  B <- splines::ns(v, df = df)
  function(yeni) {
    Z <- predict(B, yeni)
    unclass(cbind(yeni, Z[, -ncol(Z), drop = FALSE]))
  }
}
egri <- function(d, surekli, rhs, izgara, taban = NULL, response = "both") {
  if (is.null(taban)) taban <- spline_taban(d[[surekli]])
  olcek <- attr(scale(taban(d[[surekli]])), "scaled:scale")
  S <- function(v) sweep(taban(v), 2, olcek, "/")
  Zf <- if (length(rhs)) model.matrix(reformulate(rhs), d)[, -1, drop = FALSE] else NULL
  kur <- function(m, v) {
    s <- S(v)
    cbind(1, m, s, m * s, Zf)
  }
  y <- d[[response]]
  w <- d$w / mean(d$w)
  X <- kur(d$no, d[[surekli]])
  b <- uydur(X, y, w)
  mu <- plogis(drop(X %*% b))
  ib <- (X * (w * (y - mu))) %*% solve(crossprod(X, X * (w * mu * (1 - mu))))
  nokta <- function(m, v) {
    Xn <- kur(rep(m, nrow(d)), rep(v, nrow(d)))
    p <- plogis(drop(Xn %*% b))
    e <- weighted.mean(p, w)
    list(e = e, u = w * (p - e) / sum(w) + drop(ib %*% (colSums(Xn * (w * p * (1 - p))) / sum(w))))
  }
  q <- ncol(S(d[[surekli]][1:2]))
  V <- cluster_cov(ib, d$id)
  wald <- function(j) {
    W <- drop(crossprod(b[j], solve(V[j, j], b[j])))
    data.frame(chisq = W, df = length(j), p = pchisq(W, length(j), lower.tail = FALSE))
  }
  tablo <- do.call(rbind, lapply(izgara, function(v) {
    a <- nokta(0, v)
    h <- nokta(1, v)
    f <- function(ad, e, u) {
      se <- sqrt(cluster_cov(u, d$id)[1, 1])
      data.frame(x = v, seri = ad, pct = 100 * e, lo = 100 * (e - qnorm(.975) * se), hi = 100 * (e + qnorm(.975) * se))
    }
    rbind(f("meeting", a$e, a$u), f("no_meeting", h$e, h$u), f("difference", h$e - a$e, h$u - a$u))
  }))
  ilk <- 2 + seq_len(q)
  capraz <- 2 + q + seq_len(q)
  list(tablo = tablo, mu = mu,
       test = rbind(data.frame(test = "nonlinearity", wald(c(ilk[-1], capraz[-1]))),
                    data.frame(test = "difference_varies", wald(capraz)),
                    data.frame(test = "difference_varies_nonlinearly", wald(capraz[-1]))))
}
aralik_sinir <- function(v, g) {
  a <- max(tapply(v, g, quantile, .01, names = FALSE))
  b <- min(tapply(v, g, quantile, .99, names = FALSE))
  stopifnot(all(tapply(v <= a, g, sum) >= 20), all(tapply(v >= b, g, sum) >= 20))
  c(a, b)
}
yas_sinir <- aralik_sinir(shared$FK070, shared$meet)
gel_sinir <- aralik_sinir(shared$lgel, shared$meet)
yas_izgara <- seq(yas_sinir[1], yas_sinir[2], by = .5)
gel_izgara <- seq(gel_sinir[1], gel_sinir[2], length.out = 61)
rhs_yas <- setdiff(adj, "splines::ns(FK070, df = 4)")
rhs_gel <- setdiff(adj, "factor(gelir_dilim5)")
e_yas_ham <- egri(shared, "FK070", character(0), yas_izgara)
e_yas <- egri(shared, "FK070", rhs_yas, yas_izgara)
e_gel_ham <- egri(shared, "lgel", character(0), gel_izgara)
e_gel <- egri(shared, "lgel", rhs_gel, gel_izgara)
d40 <- rbind(data.frame(variable = "age", e_yas$test), data.frame(variable = "income", e_gel$test))
ana_test <- d40$test %in% c("nonlinearity", "difference_varies")
d40$p_holm <- NA_real_
d40$p_holm[ana_test] <- p.adjust(d40$p[ana_test], "holm")
yaz(d40, "40_linearity_tests")
m_duz <- fit_margins(shared, "meet", c(setdiff(adj, c("splines::ns(FK070, df = 4)", "factor(gelir_dilim5)")), "FK070", "lgel"))
m_spl <- fit_margins(shared, "meet", c(setdiff(adj, c("splines::ns(FK070, df = 4)", "factor(gelir_dilim5)")),
                                     "splines::ns(FK070, df = 4)", "splines::ns(lgel, df = 4)"))
d40c <- rbind(data.frame(specification = "primary_model_age_spline_income_fifths", contr(main, C1, FALSE)),
              data.frame(specification = "age_and_income_straight_lines", contr(m_duz, C1, FALSE)),
              data.frame(specification = "age_and_income_splines", contr(m_spl, C1, FALSE)))
d40c$shift_from_primary_pp <- d40c$diff_pp - d40c$diff_pp[1]
yaz(d40c, "40_linearity_comparison")
d41 <- rbind(data.frame(variable = "age", curve = "unadjusted", e_yas_ham$tablo),
             data.frame(variable = "age", curve = "adjusted", e_yas$tablo),
             data.frame(variable = "income", curve = "unadjusted", e_gel_ham$tablo),
             data.frame(variable = "income", curve = "adjusted", e_gel$tablo))
d41$x_display <- ifelse(d41$variable == "income", 2^d41$x, d41$x)
yaz(d41, "41_curves")
yaz(d41, "fig2_curves", fv)
fark_ozet <- do.call(rbind, lapply(c("age", "income"), function(v) {
  t <- subset(d41, variable == v & curve == "adjusted" & seri == "difference")
  data.frame(variable = v, min_diff = min(t$pct), at_min = t$x_display[which.min(t$pct)],
             max_diff = max(t$pct), at_max = t$x_display[which.max(t$pct)],
             range_from = min(t$x_display), range_to = max(t$x_display))
}))
yaz(fark_ozet, "41_curve_difference_range")

sacilim <- function(d, surekli, grup, kutu) {
  do.call(rbind, lapply(split(d, d[[grup]]), function(v) {
    v <- v[order(v[[surekli]]), ]
    pay <- (cumsum(v$w) - v$w / 2) / sum(v$w)
    v$k <- cut(pay, seq(0, 1, length.out = kutu[[as.character(v[[grup]][1])]] + 1), labels = FALSE)
    esit <- ave(v$k, v[[surekli]], FUN = min)
    do.call(rbind, lapply(split(v, esit), function(g)
      data.frame(grup = as.character(g[[grup]][1]), n = nrow(g), olay = sum(g$both),
                 x = weighted.mean(g[[surekli]], g$w), pct = 100 * weighted.mean(g$both, g$w))))
  }))
}
kutu_sec <- function(d, surekli) {
  sonuc_k <- list()
  for (g in levels(d$meet)) {
    v <- droplevels(d[d$meet == g, ])
    for (kk in 20:3) {
      s <- sacilim(v, surekli, "meet", setNames(list(kk), g))
      if (all(s$n >= 100, s$olay >= 50, s$n - s$olay >= 50)) break
    }
    sonuc_k[[g]] <- kk
  }
  sonuc_k
}
k_yas <- kutu_sec(shared, "FK070")
k_gel <- kutu_sec(shared, "lgel")
d42 <- rbind(data.frame(variable = "age", sacilim(shared, "FK070", "meet", k_yas)),
             data.frame(variable = "income", sacilim(shared, "lgel", "meet", k_gel)))
stopifnot(all(d42$n >= 100), all(d42$olay >= 50), all(d42$n - d42$olay >= 50))
d42$x_display <- ifelse(d42$variable == "income", 2^d42$x, d42$x)
yaz(d42[, names(d42) != "olay"], "42_scatter_points")
yaz(d42, "fig2_points", fv)
agirlikli_nicelik <- function(v, w, p) {
  o <- order(v)
  cw <- cumsum(w[o]) / sum(w)
  v[o][which(cw >= p)[1]]
}
serit <- do.call(rbind, lapply(c("FK070", "lgel"), function(v)
  do.call(rbind, lapply(levels(shared$meet), function(g) {
    s <- shared[shared$meet == g, ]
    q <- sapply(c(.1, .25, .5, .75, .9), function(p) agirlikli_nicelik(s[[v]], s$w, p))
    data.frame(variable = ifelse(v == "FK070", "age", "income"), group = g,
               p10 = q[1], p25 = q[2], p50 = q[3], p75 = q[4], p90 = q[5])
  }))))
gelir_satir <- serit$variable == "income"
serit[gelir_satir, c("p10", "p25", "p50", "p75", "p90")] <- 2^serit[gelir_satir, c("p10", "p25", "p50", "p75", "p90")]
yaz(serit, "42_distribution_strip")
yaz(serit, "fig2_strip", fv)

kutulu_artik <- function(d, mu, v, kutu = 20) {
  o <- order(d[[v]])
  pay <- (cumsum(d$w[o]) - d$w[o] / 2) / sum(d$w)
  k <- integer(nrow(d))
  k[o] <- cut(pay, seq(0, 1, length.out = kutu + 1), labels = FALSE)
  k <- ave(k, d[[v]], FUN = min)
  r <- d$both - mu
  do.call(rbind, lapply(split(seq_len(nrow(d)), k), function(i) {
    ww <- d$w[i]
    se <- sqrt(sum(ww^2 * mu[i] * (1 - mu[i]))) / sum(ww)
    data.frame(x = weighted.mean(d[[v]][i], ww), n = length(i), olay = sum(d$both[i]),
               mean_residual = 100 * weighted.mean(r[i], ww),
               band = 100 * 2 * se, mean_fitted = 100 * weighted.mean(mu[i], ww))
  }))
}
d40r <- rbind(data.frame(variable = "age", kutulu_artik(shared, main$mu, "FK070")),
              data.frame(variable = "income", kutulu_artik(shared, main$mu, "lgel")))
d40r$x_display <- ifelse(d40r$variable == "income", 2^d40r$x, d40r$x)
stopifnot(all(d40r$n >= 100), all(d40r$olay >= 50), all(d40r$n - d40r$olay >= 50))
yaz(d40r[, names(d40r) != "olay"], "40_binned_residuals")
yaz(d40r, "figS_binned_residuals", fv)

adim("Altı sıklığın dağılımı (43)")
sira <- c(`6` = "never", `15` = "less_than_weekly", `14` = "1_3_per_week", `13` = "4_6_per_week",
          `12` = "once_daily", `11` = "twice_or_more_daily")
dagilim <- function(seyrek, gunluk) {
  do.call(rbind, lapply(c("MODUL1_F_8", "MODUL1_F_9"), function(v)
    do.call(rbind, lapply(levels(x$profile), function(p) {
      d <- x[x$profile == p, ]
      kat <- unname(sira[as.character(d[[v]])])
      duz <- unname(sira)
      if (seyrek) {
        kat[kat %in% c("never", "less_than_weekly")] <- "less_than_weekly_or_never"
        duz <- c("less_than_weekly_or_never", setdiff(duz, c("never", "less_than_weekly")))
      }
      if (gunluk) {
        kat[kat %in% c("once_daily", "twice_or_more_daily")] <- "once_daily_or_more"
        duz <- c(setdiff(duz, c("once_daily", "twice_or_more_daily")), "once_daily_or_more")
      }
      f <- factor(kat, levels = duz)
      data.frame(food = ifelse(v == "MODUL1_F_8", "fruit", "vegetables"), profile = p, frequency = duz,
                 n = as.vector(table(f)), pct = 100 * as.vector(tapply(d$w, f, sum)) / sum(d$w))
    }))))
}
d43 <- dagilim(FALSE, FALSE)
d43$pct[is.na(d43$pct)] <- 0
yaz(d43, "43_frequency_distribution_unmerged", den)
seyrek_birlesti <- any(d43$n[d43$frequency %in% c("never", "less_than_weekly")] < 20)
gunluk_birlesti <- any(d43$n[d43$frequency == "twice_or_more_daily"] < 20)
d43 <- dagilim(seyrek_birlesti, gunluk_birlesti)
d43$pct[is.na(d43$pct)] <- 0
stopifnot(all(d43$n >= 20))
d43$rarest_two_merged <- seyrek_birlesti
d43$daily_two_merged <- gunluk_birlesti
yaz(d43, "43_frequency_distribution")
yaz(d43, "fig1_distribution", fv)
yaz(m3$tab, "fig1_profiles", fv)
yaz(rbind(d11, d25), "fig1_contrasts", fv)

adim("Tasarım etkisi (32) ve görülebilen en küçük fark (39)")
son_adim <- subset(d35, variant == "main" & step == "plus_living")
t24 <- function(e, cc) subset(d24, exposure == e & analysis == "fully_adjusted_model" & contrast == cc)
t31 <- function(m, cc) subset(d31, model == m & contrast == cc)
t09 <- function(cc) subset(d09, model == "main" & contrast == cc)
tt <- function(ad, s, holm = FALSE) data.frame(estimate = ad, diff_pp = s$diff_pp, se_pp = s$se_pp, p = s$p,
                                               p_shown = if (holm) s$p_holm else s$p, p_shown_is_holm = holm)
tahminler <- rbind(
  tt("primary_model_difference", d06),
  tt("women_primary", t31("primary_model", "women_no_minus_yes")),
  tt("men_primary", t31("primary_model", "men_no_minus_yes")),
  tt("women_minus_men_difference", t31("primary_model", "women_minus_men_difference")),
  tt("reason_financial_minus_yes", t09("financial_minus_yes"), TRUE),
  tt("reason_other_minus_yes", t09("other_minus_yes"), TRUE),
  tt("reason_financial_minus_other", t09("financial_minus_other"), TRUE),
  tt("fully_adjusted_difference", t24("meet", "no_minus_yes")),
  tt("women_fully_adjusted", t31("fully_adjusted_model", "women_no_minus_yes")),
  tt("men_fully_adjusted", t31("fully_adjusted_model", "men_no_minus_yes")),
  tt("women_minus_men_fully_adjusted", t31("fully_adjusted_model", "women_minus_men_difference")),
  tt("reason_financial_minus_yes_fully_adjusted", t24("reason", "financial_minus_yes"), TRUE),
  tt("reason_other_minus_yes_fully_adjusted", t24("reason", "other_minus_yes"), TRUE),
  tt("reason_financial_minus_other_fully_adjusted", t24("reason", "financial_minus_other"), TRUE),
  tt("four_profiles_living_with_others", subset(d11, contrast == "shared_no_minus_shared_yes")),
  tt("four_profiles_living_alone", subset(d11, contrast == "alone_no_minus_alone_yes")),
  tt("interaction_alone_minus_shared", subset(d11, contrast == "interaction_alone_minus_shared")),
  tt("living_arrangement_gets_together", subset(d25, contrast == "alone_yes_minus_shared_yes")),
  tt("living_arrangement_does_not", subset(d25, contrast == "alone_no_minus_shared_no")),
  tt("living_arrangement_average", subset(d25, contrast == "average_alone_minus_shared")),
  tt("shared_no_minus_alone_yes", subset(d11, contrast == "shared_no_minus_alone_yes")),
  tt("block_model_last_step", son_adim),
  tt("couple_households", subset(d30, model == "primary_model")),
  tt("couple_households_fully_adjusted", subset(d30, model == "fully_adjusted_model")),
  tt("one_older_person_households", subset(d19, model == "one_older_person")))
stopifnot(nrow(tahminler) == 25, !anyDuplicated(tahminler$estimate), !anyNA(tahminler$se_pp))
d32 <- do.call(rbind, lapply(seq_len(nrow(tahminler)), function(i) do.call(rbind, lapply(c(1, 2, 3), function(f) {
  s <- tahminler[i, ]
  se <- s$se_pp * sqrt(f)
  data.frame(estimate = s$estimate, variance_multiplier = f, diff_pp = s$diff_pp, se_pp = se,
             lo = s$diff_pp - qnorm(.975) * se, hi = s$diff_pp + qnorm(.975) * se,
             p = 2 * pnorm(-abs(s$diff_pp / se)))
}))))
yaz(d32, "32_design_effect")
d39 <- data.frame(tahminler, mde_pp = 2.80 * tahminler$se_pp,
                  multiplier_to_zero = (tahminler$diff_pp / (qnorm(.975) * tahminler$se_pp))^2)
yaz(d39, "39_minimum_detectable_difference")
adim("Analizler bitti")
x$tek_yasli <- as.integer(as.integer(n65[as.character(x$hane_kimlik)]) == 1)
stopifnot(sum(x$tek_yasli == 1 & x$alone == 0) == 2808)
saveRDS(x, file.path(onb, "tablo_kisi.rds"))
adim("Python ile bağımsız kontrol (18)")
py <- Sys.getenv("PYTHON", "python")
Sys.setenv(PYTHONIOENCODING = "utf-8")
stopifnot(nzchar(Sys.which(py)), system2(py, c("-I", "-B", shQuote(file.path("Codes", "bootstrap_kontrol.py")))) == 0)
source(file.path("Codes", "tablolar.R"), encoding = "UTF-8")
