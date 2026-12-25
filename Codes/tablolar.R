if (!exists("sonuc")) {
  options(stringsAsFactors = FALSE, warn = 1)
  sonuc <- "Results"
  den <- file.path(sonuc, "denetim")
  kayit <- file.path(sonuc, "log")
  ekler <- file.path(sonuc, "Supplementary")
  onb <- file.path("R_Data ve Python Data", "onbellek")
}
suppressPackageStartupMessages({
  library(officer)
  library(flextable)
  library(writexl)
  library(readxl)
  library(jsonlite)
})
source(file.path("Codes", "sayi_bicim.R"), encoding = "UTF-8")
et <- fromJSON(file.path("Codes", "etiketler.json"))
oge <- fromJSON(file.path("Codes", "oge_sirasi.json"))
kisi <- if (exists("x") && is.data.frame(x) && nrow(x) == 8998) x else readRDS(file.path(onb, "tablo_kisi.rds"))
stopifnot(nrow(kisi) == 8998)

py <- Sys.getenv("PYTHON", "python")
if (nzchar(Sys.which(py))) {
  Sys.setenv(PYTHONIOENCODING = "utf-8")
  py_cikti <- system2(py, c("-I", "-B", shQuote(file.path("Codes", "sayi_bicim.py"))), stdout = TRUE)
  Encoding(py_cikti) <- "UTF-8"
  r_cikti <- enc2utf8(sinama_metni())
  stopifnot(length(py_cikti) == length(r_cikti), identical(py_cikti, r_cikti))
  writeLines(c(paste0("R ve Python sayı biçimleyicisi aynı: ", length(r_cikti), " sınama değeri"),
               paste(r_cikti, collapse = " | ")), file.path(den, "sayi_bicim_esitligi.txt"), useBytes = TRUE)
} else {
  writeLines("Python bulunamadı; biçimleyici eşitliği sınanmadı", file.path(den, "sayi_bicim_esitligi.txt"))
}

oku <- function(ad, yer = sonuc) read.csv(file.path(yer, paste0(ad, ".csv")), fileEncoding = "UTF-8", check.names = FALSE)
sablon <- if (file.exists("Word_Sablonu.docx")) "Word_Sablonu.docx" else NULL
dikey_gen <- 16 / 2.54
yatay_gen <- 24.7 / 2.54
yazi <- "Times New Roman"
cizgi_kalin <- fp_border(color = "black", width = 1)
cizgi_ince <- fp_border(color = "black", width = 0.5)
not_agirlik <- et$notes$weights
not_ga <- et$notes$ci
not_kucuk <- et$notes$small
not_ga_kisa <- sub("\\.$", "", not_ga)
not_pp <- "pp, percentage points"
not_birincil <- "primary model, weighted logistic model of people living with others adjusted for age (natural cubic spline), sex, education, income fifth, region, chronic illness, activity limitation, marital status and household size"
not_tam <- "fully adjusted model, the primary model plus making ends meet, walking difficulty, affording a meal with meat, chicken or fish every second day and the five personal items"
not_kisisel <- "personal items, replacing worn-out clothes, having two pairs of shoes, a regular paid leisure activity, a small sum to spend on oneself and internet at home"
not_sayim <- "deprivation count, number of the five personal items lacked because the person cannot afford them (0, 1, 2, or 3 or more)"
not_dort <- "four-profile model, the model of all older adults comparing the four combinations of living arrangement and getting together monthly, adjusted for age, sex, education, income fifth, region, chronic illness and activity limitation"
not_son_adim <- paste0("last step of the block model, the model of all older adults with the five blocks and getting together monthly (", oge$tablolar$basamaklar, ")")
not_tanim <- function(...) {
  s <- paste(c(...), collapse = "; ")
  paste0(toupper(substr(s, 1, 1)), substring(s, 2), ".")
}

hucre_np <- function(gosterge, grup, w, d = 1) {
  n <- sum(gosterge & grup)
  m <- sum(grup)
  stopifnot(n >= 20, m - n >= 20)
  pct <- 100 * sum(w[gosterge & grup]) / sum(w[grup])
  paste0(tam_sayi(n), " (", sayi(pct, d), ")", if (n < 50 || m - n < 50) "†" else "")
}

tablo_kur <- function(govde, basliklar, ust = NULL, girinti = integer(0), grup = integer(0), notlar = character(0),
                      birlesik = list(), genislik = dikey_gen, ilk_oran = 0.34, oranlar = NULL, sol = 1L) {
  k <- ncol(govde)
  names(govde) <- paste0("s", seq_len(k))
  ft <- flextable(govde)
  ft <- set_header_labels(ft, values = setNames(as.list(basliklar), names(govde)))
  if (!is.null(ust)) {
    ft <- add_header_row(ft, values = ust$values, colwidths = ust$colwidths)
    ft <- merge_v(ft, j = 1, part = "header")
  }
  for (b in birlesik) ft <- merge_at(ft, i = b$i, j = b$j, part = "body")
  ft <- font(ft, fontname = yazi, part = "all")
  ft <- fontsize(ft, size = 9, part = "all")
  ft <- border_remove(ft)
  ft <- hline_top(ft, border = cizgi_kalin, part = "header")
  ft <- hline_bottom(ft, border = cizgi_ince, part = "header")
  ft <- hline_bottom(ft, border = cizgi_kalin, part = "body")
  ft <- bold(ft, part = "header")
  ft <- align(ft, align = "center", part = "all")
  ft <- align(ft, j = sol, align = "left", part = "all")
  ft <- valign(ft, valign = "bottom", part = "header")
  ft <- valign(ft, valign = "top", part = "body")
  ft <- padding(ft, padding.top = 1, padding.bottom = 1, padding.left = 3, padding.right = 3, part = "all")
  if (length(girinti)) ft <- padding(ft, i = girinti, j = 1, padding.left = 12, part = "body")
  if (length(grup)) ft <- italic(ft, i = grup, part = "body")
  if (length(notlar)) {
    ft <- add_footer_lines(ft, values = notlar)
    ft <- font(ft, fontname = yazi, part = "footer")
    ft <- fontsize(ft, size = 8, part = "footer")
    ft <- align(ft, align = "left", part = "footer")
    ft <- padding(ft, padding.top = 0, padding.bottom = 0, padding.left = 3, part = "footer")
  }
  if (is.null(oranlar)) oranlar <- c(ilk_oran, rep((1 - ilk_oran) / (k - 1), k - 1))
  stopifnot(length(oranlar) == k, abs(sum(oranlar) - 1) < 1e-8)
  ft <- width(ft, j = seq_len(k), width = genislik * oranlar)
  ft <- set_table_properties(ft, layout = "fixed", opts_word = list(split = FALSE))
  ft <- paginate(ft, init = FALSE, hdr_ftr = TRUE)
  n <- nrow_part(ft, "body")
  ft <- keep_with_next(ft, i = unique(c(seq_len(min(2L, n)), grup, n)), value = TRUE, part = "body")
  ft
}

duz_baslik <- function(basliklar, ust) {
  if (is.null(ust)) return(basliklar)
  u <- rep(ust$values, ust$colwidths)
  ifelse(nzchar(u) & u != basliklar, ifelse(nzchar(basliklar), paste0(u, ": ", basliklar), u), basliklar)
}

kitap <- list()
tablolar_listesi <- list()

tablo_yaz <- function(kod, baslik, govde, basliklar, ust = NULL, notlar = character(0), yatay = FALSE,
                      girinti = integer(0), grup = integer(0), birlesik = list(), ilk_oran = 0.34, oranlar = NULL, sol = 1L, ek = FALSE) {
  no <- oge$tablolar[[kod]]
  stopifnot(!is.null(no))
  dosya <- gsub(" ", "", no)
  yer <- if (ek) ekler else sonuc
  gen <- if (yatay) yatay_gen else dikey_gen
  ft <- tablo_kur(govde, basliklar, ust, girinti, grup, notlar, birlesik, gen, ilk_oran, oranlar, sol)
  doc <- read_docx(sablon)
  if (yatay) {
    doc <- body_set_default_section(doc, prop_section(
      page_size = page_size(width = 29.7 / 2.54, height = 21 / 2.54, orient = "landscape"),
      page_margins = page_mar(top = 2.5 / 2.54, bottom = 2.5 / 2.54, left = 2.5 / 2.54, right = 2.5 / 2.54,
                              header = 1.25 / 2.54, footer = 1.25 / 2.54, gutter = 0)))
  }
  yazim <- fp_text(font.family = yazi, font.size = 9)
  doc <- body_add_fpar(doc, fpar(ftext(paste0(no, ". "), update(yazim, bold = TRUE)), ftext(baslik, yazim),
                                 fp_p = fp_par(padding.bottom = 4, keep_with_next = TRUE)), pos = "on")
  doc <- body_add_flextable(doc, ft, align = "left")
  print(doc, target = file.path(yer, paste0(dosya, ".docx")))
  duz <- gsub("\n", " ", duz_baslik(basliklar, ust), fixed = TRUE)
  cikti <- rbind(setNames(as.data.frame(as.list(duz)), paste0("s", seq_along(duz))),
                 setNames(govde, paste0("s", seq_along(duz))))
  if (length(notlar)) {
    nt <- as.data.frame(matrix("", length(notlar), length(duz)))
    nt[, 1] <- notlar
    cikti <- rbind(cikti, setNames(nt, paste0("s", seq_along(duz))))
  }
  write.table(cikti, file.path(yer, paste0(dosya, ".csv")), sep = ",", row.names = FALSE, col.names = FALSE,
              fileEncoding = "UTF-8", qmethod = "double")
  bos <- setNames(as.data.frame(matrix("", 1, length(duz))), paste0("s", seq_along(duz)))
  ust_satir <- bos
  ust_satir[1, 1] <- paste0(no, ". ", baslik)
  kitap[[no]] <<- rbind(ust_satir, bos, cikti)
  tablolar_listesi[[no]] <<- list(dosya = file.path(yer, paste0(dosya, ".docx")), baslik = baslik)
  invisible(ft)
}

prof <- c("shared_yes", "shared_no", "alone_yes", "alone_no")
g <- lapply(prof, function(p) kisi$profile == p)
w <- kisi$w
satirlar <- list()
t1_deger <- list()
ekle_satir <- function(etiket, degerler) satirlar[[length(satirlar) + 1]] <<- c(etiket, degerler)
deger_ekle <- function(etiket, profil, n, pct = NA_real_, ort = NA_real_, ss = NA_real_)
  t1_deger[[length(t1_deger) + 1]] <<- data.frame(characteristic = etiket, profile = profil, n = n, pct = pct, mean = ort, sd = ss)
ekle_satir("People, n (weighted % of all older adults)", vapply(seq_along(g), function(i) {
  gg <- g[[i]]
  deger_ekle("People", prof[i], sum(gg), 100 * sum(w[gg]) / sum(w))
  paste0(tam_sayi(sum(gg)), " (", sayi(100 * sum(w[gg]) / sum(w), 1), ")")
}, ""))
ekle_satir("Age, years, mean (SD)", vapply(seq_along(g), function(i) {
  gg <- g[[i]]
  m <- sum(w[gg] * kisi$FK070[gg]) / sum(w[gg])
  s <- sqrt(sum(w[gg] * (kisi$FK070[gg] - m)^2) / sum(w[gg]))
  deger_ekle("Age, years", prof[i], sum(gg), ort = m, ss = s)
  paste0(sayi(m, 1), " (", sayi(s, 1), ")")
}, ""))
t1_kat <- function(etiket, gosterge, sutun = seq_along(g), anahtar = etiket)
  ekle_satir(etiket, vapply(seq_along(g), function(i) {
    if (!(i %in% sutun)) return("—")
    gg <- g[[i]]
    deger_ekle(anahtar, prof[i], sum(gosterge & gg), 100 * sum(w[gosterge & gg]) / sum(w[gg]))
    hucre_np(gosterge, gg, w)
  }, ""))
t1_kat("Women", kisi$FK090 == 2)
grup_satir <- integer(0)
girinti_satir <- integer(0)
t1_grup <- function(etiket, liste, sutun = seq_along(g)) {
  ekle_satir(etiket, rep("", 4))
  grup_satir <<- c(grup_satir, length(satirlar))
  for (nm in names(liste)) {
    t1_kat(nm, liste[[nm]], sutun, paste0(etiket, ": ", nm))
    girinti_satir <<- c(girinti_satir, length(satirlar))
  }
}
t1_grup("Marital status", list("Married" = kisi$mar == "married", "Widowed" = kisi$mar == "widowed",
                               "Never married or divorced" = kisi$mar == "other"))
t1_grup("Household size, people", list("2" = kisi$hane_buyuklugu == 2, "3" = kisi$hane_buyuklugu == 3,
                                       "4 or more" = kisi$hane_buyuklugu >= 4), sutun = 1:2)
t1_grup("Education", list("No diploma" = kisi$edu == 1, "Primary or 8-year basic" = kisi$edu == 2,
                          "Lower secondary or higher" = kisi$edu >= 3))
t1_grup("Equivalized income fifth, national", setNames(lapply(1:5, function(k) kisi$gelir_dilim5 == k),
                                                       c("1 (lowest)", "2", "3", "4", "5 (highest)")))
t1_kat("Chronic illness", kisi$FS020 == 1)
t1_kat("Limited in usual activities", kisi$FS030 %in% 1:2)
t1_grup("Difficulty walking or climbing steps", list("Some difficulty" = kisi$walk == "some",
                                                     "Great difficulty or cannot" = kisi$walk == "major"))
t1_kat("Does not leave home", kisi$homebound == "does_not")
t1_kat("Household makes ends meet with difficulty or great difficulty", kisi$HE040 %in% 1:2)
t1_kat("Household cannot afford a meal with meat, chicken or fish every second day", kisi$HE090 == 2)
t1_kat("Eats fruit every day", kisi$fruit == 1)
t1_kat("Eats vegetables or salad every day", kisi$veg == 1)
t1_kat("Eats both fruit and vegetables every day", kisi$both == 1)
t1 <- as.data.frame(do.call(rbind, satirlar))
t1v <- do.call(rbind, t1_deger)
stopifnot(all(t1v$n >= 20))
write.csv(t1v, file.path(sonuc, "44_table1_values.csv"), row.names = FALSE, na = "", fileEncoding = "UTF-8")
tablo_yaz("profiller", "Characteristics of older adults by living arrangement and monthly get-togethers, Türkiye, 2025.",
          t1, c("Characteristic", et$meet$yes, et$meet$no, et$meet$yes, et$meet$no),
          ust = list(values = c("", et$living$shared, et$living$alone), colwidths = c(1, 2, 2)),
          notlar = c("Values are n (weighted %) unless stated otherwise; n is unweighted, whereas percentages, the mean and the standard deviation (SD) are weighted (person weight FB030). Income fifths are fifths of equivalized household disposable income in the national distribution. Lower secondary, upper secondary and tertiary education are combined because each had fewer than 20 people living alone who do not get together monthly. Household size applies only to people living with others (—), and region, which is also an adjustment variable, is not shown. Fruit includes canned and dried fruit and excludes all fruit juice, vegetables or salad exclude potatoes, soups and vegetable juice, and both items have weekly answer categories, the fruit item naming a typical week.",
                     not_kucuk),
          girinti = girinti_satir, grup = grup_satir, ilk_oran = 0.36)

d05 <- oku("05_main_standardized")
d06 <- oku("06_main_difference")
d07 <- oku("07_reason_standardized")
d09 <- subset(oku("09_reason_posthoc"), model == "main")
d24 <- oku("24_fully_adjusted")
d24g <- oku("24_fully_adjusted_reason_omnibus")
d31 <- oku("31_women_and_men")
d31s <- subset(oku("31_women_and_men_standardized"), model == "primary_model")
d04 <- oku("04_reasons_shared_raw")
d02 <- oku("02_profiles_raw")
d17 <- oku("17_flow")
ga <- function(s) tahmin_ga(s$diff_pp, s$lo, s$hi, 1)
f24 <- function(e, c) subset(d24, exposure == e & analysis == "fully_adjusted_model" & contrast == c)
f31 <- function(m, c) subset(d31, model == m & contrast == c)
n_yes <- d02$n[d02$group == "shared_yes"]
n_no <- d02$n[d02$group == "shared_no"]
pct_g <- function(tab, grp) sayi(tab$pct[tab$group == grp], 1)
t2 <- rbind(
  c("All people living with others", tam_sayi(n_yes), pct_g(d05, "yes"), tam_sayi(n_no), pct_g(d05, "no"),
    ga(d06), p_bicim(d06$p), ga(f24("meet", "no_minus_yes"))),
  c("Sex", rep("", 7)),
  c("Women", tam_sayi(d31s$n[d31s$group == "women_yes"]), pct_g(d31s, "women_yes"),
    tam_sayi(d31s$n[d31s$group == "women_no"]), pct_g(d31s, "women_no"),
    ga(f31("primary_model", "women_no_minus_yes")), p_bicim(f31("primary_model", "women_no_minus_yes")$p),
    ga(f31("fully_adjusted_model", "women_no_minus_yes"))),
  c("Men", tam_sayi(d31s$n[d31s$group == "men_yes"]), pct_g(d31s, "men_yes"),
    tam_sayi(d31s$n[d31s$group == "men_no"]), pct_g(d31s, "men_no"),
    ga(f31("primary_model", "men_no_minus_yes")), p_bicim(f31("primary_model", "men_no_minus_yes")$p),
    ga(f31("fully_adjusted_model", "men_no_minus_yes"))),
  c("Women minus men", "", "", "", "", ga(f31("primary_model", "women_minus_men_difference")),
    p_bicim(f31("primary_model", "women_minus_men_difference")$p),
    ga(f31("fully_adjusted_model", "women_minus_men_difference"))),
  c("Reason for not getting together", rep("", 7)),
  c(et$reason$financial, tam_sayi(n_yes), pct_g(d07, "yes"), tam_sayi(d04$n[d04$group == "no_financial"]),
    pct_g(d07, "no_financial"), ga(subset(d09, contrast == "financial_minus_yes")),
    p_bicim(subset(d09, contrast == "financial_minus_yes")$p_holm), ga(f24("reason", "financial_minus_yes"))),
  c(et$reason$other, tam_sayi(n_yes), pct_g(d07, "yes"), tam_sayi(d04$n[d04$group == "no_other"]),
    pct_g(d07, "no_other"), ga(subset(d09, contrast == "other_minus_yes")),
    p_bicim(subset(d09, contrast == "other_minus_yes")$p_holm), ga(f24("reason", "other_minus_yes"))),
  c(paste(et$reason$financial, "minus", tolower(et$reason$other)), "", "", "", "",
    ga(subset(d09, contrast == "financial_minus_other")), p_bicim(subset(d09, contrast == "financial_minus_other")$p_holm),
    ga(f24("reason", "financial_minus_other"))),
  c("Test of no difference across the three responses, χ²(2)", "", "", "", "",
    sayi(d24g$chisq[d24g$model == "primary_model"], 1), p_bicim(d24g$p[d24g$model == "primary_model"]),
    paste0(sayi(d24g$chisq[d24g$model == "fully_adjusted_model"], 1), " (p ",
           ifelse(d24g$p[d24g$model == "fully_adjusted_model"] < 0.001, "< 0.001",
                  paste("=", p_bicim(d24g$p[d24g$model == "fully_adjusted_model"]))), ")")),
  c("People (households)", paste0(tam_sayi(d17$people[d17$population == "shared"]), " (",
                                  tam_sayi(d17$households[d17$population == "shared"]), ")"), rep("", 6)))
t2 <- as.data.frame(t2)
stopifnot(sum(d04$n[d04$group != "yes"]) == n_no, d31s$n[d31s$group == "women_yes"] + d31s$n[d31s$group == "men_yes"] == n_yes)
tablo_yaz("fark", "Eating both fruit and vegetables every day among older adults living with others, by monthly get-togethers, Türkiye, 2025.",
          t2, c("", "n", "%", "n", "%", "Difference, pp (95% CI)", "p", "Difference, pp (95% CI)"),
          ust = list(values = c("", et$meet$yes, et$meet$no, "Primary model", "Fully adjusted model"),
                     colwidths = c(1, 2, 2, 2, 1)),
          notlar = c("Percentages are weighted and standardized to the covariate distribution of all people living with others (g-computation), and n is unweighted. Differences are does not minus gets together, in percentage points (pp). The primary model is a weighted logistic model adjusted for age, sex, education, income fifth, region, chronic illness, activity limitation, marital status and household size, and the fully adjusted model adds making ends meet, walking difficulty, affording a meal with meat, chicken or fish every second day and the five personal items other than getting together (replacing worn-out clothes, having two pairs of shoes, a regular paid leisure activity, a small sum to spend on oneself and internet at home). In the rows for women and men, sex is not an adjustment variable.",
                     paste0("For the three reason contrasts, p values are Holm-adjusted and confidence intervals are not adjusted for multiple comparisons; in the fully adjusted model, the Holm-adjusted p values for these contrasts are ",
                            paste(p_bicim(c(f24("reason", "financial_minus_yes")$p_holm, f24("reason", "other_minus_yes")$p_holm,
                                            f24("reason", "financial_minus_other")$p_holm)), collapse = ", "), ", in the order shown. ", not_ga)),
          yatay = TRUE, girinti = c(3, 4, 5, 7, 8, 9), grup = c(2, 6),
          birlesik = list(list(i = 11, j = 2:8)), oranlar = c(0.28, 0.06, 0.06, 0.06, 0.06, 0.2, 0.08, 0.2))

d26 <- oku("26_who_is_asked")
d27 <- oku("27_gp_contact")
secim_ad <- c(alone = "People living alone", no_meeting = "People who do not get together monthly",
              alone_or_no_meeting = "People living alone or not getting together monthly")
olcut <- c("below", "strict")
kucuk_kontrol <- function(n, m) stopifnot(all(n >= 20), all(m - n >= 20))
t3a <- do.call(rbind, lapply(names(secim_ad), function(s) {
  r <- lapply(olcut, function(o) d26[d26$criterion == o & d26$asked == s, ])
  for (rr in r) kucuk_kontrol(rr$found_n, rr$below_n)
  c(secim_ad[[s]], sayi(r[[1]]$asked_pct, 1),
    unlist(lapply(r, function(rr) c(sayi(rr$found_pct, 1), sayi(rr$missed_pct, 1),
                                     tahmin_ga(rr$fark_pp, rr$fark_lo, rr$fark_hi, 1)))))
}))
b27 <- function(q, b) lapply(olcut, function(o) d27[d27$criterion == o & d27$quantity == q & d27$bound == b, ])
t3b_satir <- function(etiket, q, b) {
  r <- b27(q, b)
  for (rr in r) kucuk_kontrol(rr$olay, rr$n)
  c(etiket, "", tahmin_ga(r[[1]]$pct, r[[1]]$lo, r[[1]]$hi, 1), "", "", tahmin_ga(r[[2]]$pct, r[[2]]$lo, r[[2]]$hi, 1), "", "")
}
eksik_gp <- d27$missing_gp_item[d27$criterion == "below" & d27$bound == "missing_as_no" &
                                  d27$quantity == "gp_visit_among_living_with_others_below"]
eksik_gp_siki <- d27$missing_gp_item[d27$criterion == "strict" & d27$bound == "missing_as_no" &
                                       d27$quantity == "gp_visit_among_living_with_others_below"]
t3 <- as.data.frame(rbind(
  c("If the question were asked of", rep("", 7)),
  t3a,
  c("Contact with a family physician in the past 12 months", rep("", 7)),
  t3b_satir("Visited a family physician, % of people living with others in the column group", "gp_visit_among_living_with_others_below", "missing_as_no"),
  t3b_satir("Missing answers counted as visits", "gp_visit_among_living_with_others_below", "missing_as_yes"),
  t3b_satir("Living with others and in the column group, % of all older adults who visited a family physician", "living_with_others_below_per_100_gp_visitors", "missing_as_no"),
  t3b_satir("Gets together monthly, % of people living with others in the column group who visited a family physician", "meeting_monthly_among_living_with_others_below_gp_visitors", "missing_as_no")))
t3_birlesik <- unlist(lapply(6:9, function(i) list(list(i = i, j = 3:5), list(i = i, j = 6:8))), recursive = FALSE)
tablo_yaz("kime_sorulsun", "Older adults who would be found by asking each group about fruit and vegetables, and contact with a family physician, Türkiye, 2025.",
          t3, c("", "% of all older adults", "Found, %", "Missed, %", "Found minus asked,\npp (95% CI)",
                "Found, %", "Missed, %", "Found minus asked,\npp (95% CI)"),
          ust = list(values = c("", "Asked", "Not eating both fruit and vegetables every day",
                                "Eating both fruit and vegetables at most three times a week"), colwidths = c(1, 1, 3, 3)),
          notlar = c("Percentages are weighted, and the upper block includes all 8998 older adults. Each set of three columns refers to one column group, either people not eating both fruit and vegetables every day or people eating both at most three times a week, that is, eating fruit and eating vegetables or salad each 1–3 times a week or less often. Asked, share of all older adults who are in the group asked; found, share of the column group who are in the group asked; missed, 100 minus found; pp, percentage points. Found minus asked is zero when asking the group finds the column group no better than asking the same number of older adults at random. Differences were calculated from unrounded values.",
                     paste0("Lower block: a visit is at least one consultation with a general practitioner or family physician in the past 12 months. The ", tam_sayi(eksik_gp), " people living with others and not eating both every day (eating both at most three times a week: ", tam_sayi(eksik_gp_siki),
                            ") who did not answer because they had not needed a doctor are counted as not visiting, and as visiting in the row for missing answers. Values are % (95% CI). ", not_ga)),
          yatay = TRUE, girinti = c(2, 3, 4, 6, 7, 8, 9), grup = c(1, 5), birlesik = t3_birlesik, oranlar = c(0.24, 0.1, 0.08, 0.08, 0.17, 0.08, 0.08, 0.17))

d23 <- oku("23_eligibility")
d30f <- oku("30_couple_households_flow")
eksik_kayit <- d23$n[d23$stage == "roster_65plus"] - d23$n[d23$stage == "individual_record_65plus"]
ts1 <- data.frame(
  a = c("Aged 65 or older in the household roster, 2025", "With an individual interview record (analytic sample)",
        "Living alone", "Living with others (primary model)", "Couple-only households of two spouses"),
  b = tam_sayi(c(d23$n[1], d23$n[2], d17$people[d17$population == "alone"], d17$people[d17$population == "shared"],
                 d30f$n[2])),
  c = tam_sayi(c(d23$households[1], d23$households[2], d17$households[d17$population == "alone"],
                 d17$households[d17$population == "shared"], d30f$households[2])))
tablo_yaz("akis", "Flow of people aged 65 or older into the analytic sample.", ts1, c("Stage", "People", "Households"),
          notlar = c(paste0("Of the people aged 65 or older in the household roster, ", tam_sayi(eksik_kayit), " had no individual interview record. No model variable had missing values."),
                     "Couple-only households are two-person households in which the spouse of the reference person is recorded and the spouse links are mutual."),
          girinti = c(3, 4, 5), ilk_oran = 0.6, ek = TRUE)

degisken <- data.frame(
  variable = c("Monthly get-together", "Fruit; vegetables or salad", "Eating both fruit and vegetables every day",
               "Eating both fruit and vegetables at most three times a week", "Living arrangement", "Age", "Sex", "Education", "Region",
               "Chronic illness", "Activity limitation", "Income fifth", "Marital status", "Household size",
               "Walking difficulty", "Does not leave home", "Making ends meet", "Keeping the home warm",
               "Clothes; shoes; small sum for oneself", "Meal with meat, chicken or fish",
               "Paid leisure activity", "Internet at home; unexpected expenses", "Tobacco use", "Family physician visit",
               "Body mass index", "Person weight", "Household identifier"),
  raw_code = c("FY050", "MODUL1_F_8; MODUL1_F_9", "MODUL1_F_8, MODUL1_F_9", "MODUL1_F_8, MODUL1_F_9",
               "Derived", "FK070", "FK090", "FE030", "HB030", "FS020", "FS030", "Derived", "FB100",
               "Derived", "MODUL1_F_14", "MODUL2_F_2", "HE040", "HE110", "FY020; FY030; FY070", "HE090",
               "FY060", "FY080; HE100", "MODUL1_F_10", "MODUL1_F_2", "Derived", "FB030", "Household ID"),
  question = c("Gets together with friends, family or relatives, at home or outside (for example in a restaurant, patisserie or café), for a meal or a drink at least once a month",
               "How often the person eats fruit, including canned or dried fruit and excluding all fruit juice, in a typical week; how often the person eats vegetables or salad, excluding potatoes, soups and vegetable juice",
               "Derived from the two frequency items", "Derived from the two frequency items",
               "Number of household members", "Age at the end of the income reference year", "Sex",
               "Highest level of education completed", "Statistical region (NUTS-1)",
               "Has a chronic (long-standing) illness or health problem",
               "Limited in usual activities because of health for at least the past six months",
               "Equivalized household disposable income, fifths of the national distribution (income reference year 2024)",
               "Marital status", "Number of household members", "Difficulty walking or climbing steps",
               "Most frequent mode of transport in the past 12 months for trips other than work, such as visits and shopping: does not leave home",
               "Ability of the household to make ends meet",
               "Household can afford to keep the home adequately warm",
               "Can replace worn-out clothes with new ones; has two pairs of properly fitting shoes; spends a small sum of money on oneself most weeks",
               "Household can afford a meal with meat, chicken or fish (or vegetarian equivalent) every second day",
               "Regularly takes part in a paid leisure activity such as sport, cinema or concerts",
               "Internet connection at home for personal use; household can face unexpected expenses",
               "Frequency of using tobacco or related products, including water pipes, heated tobacco and electronic cigarettes, in the past 12 months",
               "Number of consultations with a general practitioner or family physician in the past 12 months",
               "Body mass index from reported height and weight", "Cross-sectional person weight",
               "Household identifier"),
  coding = c("1 gets together monthly; 2 no, cannot afford to; 3 no, other reasons. Does not get together monthly = 2 or 3",
             "Twice a day or more; once a day; 4–6 times a week; 1–3 times a week; less than once a week; never",
             "Both items once a day or more", "Both items 1–3 times a week, less than once a week or never",
             "1 living alone; 2 or more living with others", "Natural cubic spline, 4 df", "Women; men",
             "No diploma (0–1); primary or 8-year basic (2–3); lower secondary (4); upper secondary (5–6); tertiary (7–10)",
             "12 regions", "Yes; no", "Severely limited; limited; not limited", "1 (lowest) to 5 (highest)",
             "Married; widowed; never married or divorced", "2; 3; 4 or more", "None; some difficulty; great difficulty or cannot",
             "Yes; no", "With great difficulty; with difficulty; with some difficulty; fairly easily, easily or very easily",
             "Yes; no", "Yes; no, cannot afford to; no, other reasons (each item)", "Yes; no",
             "Yes; no, cannot afford to; no, other reasons", "Yes; no, cannot afford to; no, other reasons. Yes; no",
             "Not at all; less than daily (a few times a week, a month or a year); daily",
             "At least once; none. Blank if no doctor was needed", "kg/m²; implausible height or weight excluded", "—", "—"),
  role = c("Exposure", "Outcome components", "Outcome", "Alternative outcome", "Modifier",
           "Confounder", "Confounder", "Confounder", "Confounder", "Confounder", "Confounder", "Confounder",
           "Confounder", "Confounder", "Competing explanation", "Competing explanation", "Competing explanation",
           "Competing explanation", "Competing explanation", "Competing explanation", "Competing explanation",
           "Competing explanation", "Sensitivity adjustment", "Application", "Application", "Weight", "Clustering"),
  block = c("In every step", "—", "—", "—", "Living arrangement", "Personal characteristics", "Personal characteristics",
            "Personal characteristics", "Personal characteristics", "Health and mobility", "Health and mobility",
            "Material hardship", "Not in the block model", "Not in the block model", "Health and mobility",
            "Health and mobility", "Material hardship", "Material hardship", "Material hardship", et$blocks$meal,
            "Alternative sequence", "Alternative sequence", "Not in the block model", "—", "—", "—", "—"),
  rationale = c("The survey item closest to the social meals and drinks discussed in guidance for older adults",
                "The Turkish Dietary Guidelines (TÜBER 2022) recommend at least five portions (400 g) of fruit and vegetables every day, three of vegetables and two of fruit, whereas the survey records how often each is eaten, not how many portions",
                "Primary outcome: a person who does not eat both every day cannot meet the guideline, although eating both every day does not ensure meeting it", "Identifies people who eat both rarely, for a sensitivity analysis and the application tables",
                "Advice on eating with others is often directed at older adults who live alone, and the study asks whether the difference depends on living arrangement",
                "With age, going out becomes harder, and fresh fruit and vegetable intake has been reported to decline",
                "Who shops, cooks and visits differs by sex, and women report more fruit and vegetables",
                "Education is related to both eating habits and social networks",
                "Availability and price of fresh produce and visiting customs vary by region",
                "People with illness go out less, and the relation of illness to eating can run in either direction, so it is kept in the model",
                "People with limitations take part less in social life, and shopping and cooking become harder",
                "Related to both the food a household can buy and the cost of getting together",
                "A spouse is both a meal companion and often the person who cooks",
                "In larger households someone else may cook and shop, and the need to meet outside differs",
                "Difficulty walking limits trips both to the market and to visits",
                "A person who never goes out neither shops nor visits, but may still host guests",
                "Income does not show debt, rent or health spending, whereas this item shows whether what remains is enough",
                "Everyday deprivation that may limit both visits and fresh food",
                "Everyday deprivation, since without shoes or pocket money a person may neither go out nor visit, and fresh food may be cut first",
                "The only survey item on affording food, entered as a separate block",
                "Very close to getting together, so adjusting for it removes part of what is studied and results are shown with and without it",
                "Internet at home may reflect habit more than money, and unexpected expenses add little to income and making ends meet",
                "Smoking tends to go with lower fruit and vegetable intake and may also go with social habits, so it is added in one sensitivity analysis",
                "Shows where people not eating both every day could be reached, as an opportunity for contact rather than a measure of a program",
                "Used only to describe the share with a body mass index of 22 kg/m² or less",
                "Weighted percentages and models", "Standard errors account for clustering within households"),
  models = c("All", "Food components sensitivity", "All except the alternative outcome", "Sensitivity; application",
             "Four profiles; block model", "All", "All except the sex-specific rows", "All", "All", "All", "All",
             "All", "Primary, fully adjusted", "Primary, fully adjusted", "Fully adjusted; block model",
             "Block model", "Fully adjusted; block model", "Block model",
             "Fully adjusted; block model (shoes, clothes, small sum); fully adjusted (all five items)",
             "Fully adjusted; block model", "Fully adjusted (with and without); sensitivity",
             "Fully adjusted (internet); wider hardship block", "Sensitivity", "Application", "Application", "All", "All"))
write.csv(degisken, file.path(sonuc, "degisken_tanimlari.csv"), row.names = FALSE, fileEncoding = "UTF-8")
tablo_yaz("degiskenler", "Variables, survey items, coding, roles and rationale.", degisken[, c("variable", "raw_code", "question", "coding", "role", "block", "rationale")],
          c("Variable", "Survey code", "Survey item", "Coding", "Role", "Block in the block model", "Rationale"),
          notlar = c(paste0("Confounders form the adjustment set of the primary model. Competing explanations enter the fully adjusted model, the block model of all older adults or both, to show how much of the difference they share; does not leave home and keeping the home warm are only in the block model, and unexpected expenses only in an alternative block sequence (", oge$tablolar$basamaklar, "). Modifier, a variable across whose levels the difference is compared; sensitivity adjustment, added to the primary model in one sensitivity analysis (", oge$tablolar$duyarlilik, "); application, used only in ", oge$tablolar$kime_sorulsun, " and ", oge$tablolar$bki, ". Survey items are translated from the Turkish questionnaire and checked against the English variable descriptions that TurkStat releases with the microdata; where the two differ, the Turkish wording is followed, as for does not leave home, which the English description gives as unable to leave the house.")),
          yatay = TRUE, oranlar = c(0.11, 0.11, 0.19, 0.17, 0.09, 0.11, 0.22), sol = 1:7, ek = TRUE)

d40 <- oku("40_linearity_tests")
d40c <- oku("40_linearity_comparison")
test_ad <- c(nonlinearity = "Curve departs from a straight line", difference_varies = "Difference changes along the curve",
             difference_varies_nonlinearly = "Change in the difference departs from a straight line")
spec_ad <- c(primary_model_age_spline_income_fifths = "Primary model: age spline, income fifths",
             age_and_income_straight_lines = "Age and income as straight lines",
             age_and_income_splines = "Age and income as splines")
ts3 <- rbind(
  c("Age", "", "", ""),
  do.call(rbind, lapply(which(d40$variable == "age"), function(i)
    c(test_ad[[d40$test[i]]], paste0(sayi(d40$chisq[i], 2), " (", d40$df[i], ")"), p_bicim(d40$p[i]), p_bicim(d40$p_holm[i])))),
  c("Equivalized income", "", "", ""),
  do.call(rbind, lapply(which(d40$variable == "income"), function(i)
    c(test_ad[[d40$test[i]]], paste0(sayi(d40$chisq[i], 2), " (", d40$df[i], ")"), p_bicim(d40$p[i]), p_bicim(d40$p_holm[i])))),
  c("Difference, does not minus gets together, pp (95% CI)", "", "", ""),
  do.call(rbind, lapply(seq_len(nrow(d40c)), function(i)
    c(spec_ad[[d40c$specification[i]]], tahmin_ga(d40c$diff_pp[i], d40c$lo[i], d40c$hi[i], 1), p_bicim(d40c$p[i]), ""))))
ts3 <- as.data.frame(ts3)
tablo_yaz("dogrusallik", "Tests of linearity for age and income, and the difference under three specifications, people living with others.", ts3,
          c("Test or specification", "χ² (df) or\ndifference (95% CI)", "p", "Holm-adjusted p"),
          notlar = c("Wald tests from separate models in which age or income enters as a natural spline together with its interaction with getting together monthly, adjusted for the other covariates of the primary model. Tests of the difference concern these interaction terms on the log-odds scale. Income enters these models as the base-2 logarithm of equivalized income as a multiple of the national median, truncated at the 1st and 99th percentiles. The Holm adjustment covers the first two tests for age and for income, four tests in all. The last two specifications in the lower block replace the age spline and income fifths of the primary model with straight lines or with natural splines of age and of log income.",
                     not_tanim(not_birincil, not_ga_kisa, not_pp)),
          girinti = setdiff(seq_len(nrow(ts3)), c(1, 5, 9)), grup = c(1, 5, 9), oranlar = c(0.46, 0.24, 0.14, 0.16), ek = TRUE)

d35 <- oku("35_meeting_difference_by_step")
adim_ad <- c(unadjusted = et$steps$unadjusted, person = et$steps$person, plus_health = et$steps$plus_health,
             plus_hardship = et$steps$plus_hardship, plus_meal = et$steps$plus_meal, plus_living = et$steps$plus_living,
             change_last_minus_unadjusted = "Change, last step minus unadjusted")
varyant <- c("main", "without_homebound", "paid_leisure_added", "wide_hardship")
ts4 <- as.data.frame(do.call(rbind, lapply(names(adim_ad), function(a) {
  r <- lapply(varyant, function(v) d35[d35$variant == v & d35$step == a, ])
  c(adim_ad[[a]], sayi(r[[1]]$pct_yes, 1), sayi(r[[1]]$pct_no, 1),
    vapply(r, function(rr) tahmin_ga(rr$diff_pp, rr$lo, rr$hi, 1), ""))
})))
tablo_yaz("basamaklar", "Difference in eating both fruit and vegetables every day between older adults who do not and who do get together monthly as blocks are added, all older adults.",
          ts4, c("Step", "Gets together, %", "Does not, %", "Difference, pp (95% CI)",
                 "Without “does not leave home”", "Paid leisure added to hardship", "Internet and unexpected expenses added to hardship"),
          ust = list(values = c("", "Main sequence", "Difference in alternative sequences, pp (95% CI)"), colwidths = c(1, 3, 3)),
          notlar = c("n = 8998. Standardized percentages (g-computation) from weighted logistic models of all older adults, in which each step adds the named block to all earlier blocks and getting together monthly is in every model. Blocks: personal characteristics (age, sex, education, region); health and mobility (chronic illness, activity limitation, walking difficulty, does not leave home); material hardship (income fifth, making ends meet, keeping the home warm, clothes, shoes, small sum for oneself); food affordability (meal with meat, chicken or fish every second day); living arrangement. The alternative sequences repeat the main sequence with does not leave home removed from health and mobility, with paid leisure activity added to material hardship, or with internet at home and unexpected expenses added to material hardship.",
                     paste("Differences are does not minus gets together, and the change row uses the joint influence functions of the two models.", not_tanim(not_ga_kisa, not_pp))),
          yatay = TRUE, ilk_oran = 0.2, ek = TRUE)

d36 <- oku("36_block_shares")
yuzdelik_36 <- round(c(d36$r2_first_point_pctile, d36$r2_last_point_pctile, d36$r2_full_point_pctile[1]))
sira_sayi <- function(k) paste0(k, if (k %% 100 %in% 11:13) "th" else c("th", "st", "nd", "rd", rep("th", 6))[k %% 10 + 1])
blok_sira <- c("person", "health", "hardship", "meal", "living", "meeting")
blok_ad <- c(person = et$blocks$person, health = et$blocks$health, hardship = et$blocks$hardship, meal = et$blocks$meal,
             living = et$blocks$living, meeting = et$blocks$meet)
ts5 <- as.data.frame(do.call(rbind, lapply(blok_sira, function(b) {
  r <- d36[d36$block == b, ]
  c(blok_ad[[b]], tahmin_ga(r$r2_first, r$r2_first_lo, r$r2_first_hi, 2), tahmin_ga(r$r2_last, r$r2_last_lo, r$r2_last_hi, 2),
    tahmin_ga(r$auc_first, r$auc_first_lo, r$auc_first_hi, 1), tahmin_ga(r$auc_last, r$auc_last_lo, r$auc_last_hi, 2))
})))
ts5 <- rbind(ts5, c("All blocks", tahmin_ga(d36$r2_full[1], d36$r2_full_lo[1], d36$r2_full_hi[1], 2), "",
                    tahmin_ga(d36$auc_full[1], d36$auc_full_lo[1], d36$auc_full_hi[1], 1), ""))
yuzdelik_auc <- round(c(d36$auc_first_point_pctile, d36$auc_last_point_pctile))
tablo_yaz("blok_paylari", "Deviance explained and AUC for eating both fruit and vegetables every day by block, entered first or last, all older adults.",
          ts5, c("Block", et$position$first, et$position$last, et$position$first, et$position$last),
          ust = list(values = c("", "Deviance explained, % (95% CI)", "AUC × 100 (95% CI)"), colwidths = c(1, 2, 2)),
          notlar = c(paste0("n = 8998. The five blocks are those of ", oge$tablolar$basamaklar, ", getting together monthly is treated as a block of its own, and all blocks means the five blocks and getting together monthly in one model. Deviance explained, 1 minus model deviance over null deviance; AUC, area under the receiver operating characteristic curve, multiplied by 100. Both are measured out of sample by 10-fold cross-validation with all members of a household in the same fold, averaged over 20 splits. Entered first, the block alone; entered last, the gain when the block is added to all other blocks. A negative value, and for a block entered first an AUC × 100 of 50 or less, means that the block adds no predictive information. These values describe how much a block improves prediction out of sample, not whether it is associated with the outcome, which is tested in ", oge$tablolar$basamaklar, " and ", oge$tablolar$son_model, "."),
                     paste0("95% CI, percentile interval from 1000 household bootstrap replicates. Each replicate contains fewer distinct households than the sample, so replicate values of deviance explained tend to fall below the point estimates, which lie at the ", sira_sayi(min(yuzdelik_36)), " to ", sira_sayi(max(yuzdelik_36)), " percentiles of their replicates, and these intervals are therefore shifted downward. The same holds for AUC, whose point estimates lie at the ", sira_sayi(min(yuzdelik_auc)), " to ", sira_sayi(max(yuzdelik_auc)), " percentiles.")),
          yatay = TRUE, ilk_oran = 0.26, ek = TRUE)

d37 <- oku("37_last_model_variables")
d37_ad <- c(age_76_vs_68 = "Age 76 vs. 68", women_vs_men = "Women vs. men",
            education_lowest_vs_highest = "No diploma vs. tertiary education",
            income_lowest_vs_highest_fifth = "Lowest vs. highest income fifth",
            chronic_disease_yes_vs_no = "Chronic illness vs. none",
            activity_limitation_severe_vs_none = "Severely limited vs. not limited",
            activity_limitation_some_vs_none = "Limited vs. not limited",
            walking_some_vs_none = "Some walking difficulty vs. none",
            walking_major_vs_none = "Great walking difficulty or cannot vs. none",
            homebound_vs_goes_out = "Does not leave home vs. goes out",
            ends_meet_very_difficult_vs_easy = "Makes ends meet with great difficulty vs. fairly easily or more easily",
            ends_meet_difficult_vs_easy = "With difficulty vs. fairly easily or more easily",
            ends_meet_somewhat_difficult_vs_easy = "With some difficulty vs. fairly easily or more easily",
            cannot_heat_home_vs_can = "Cannot keep the home warm vs. can",
            clothes_cannot_afford_vs_yes = "Clothes: cannot afford to vs. yes", clothes_other_reason_vs_yes = "Clothes: other reasons vs. yes",
            shoes_cannot_afford_vs_yes = "Shoes: cannot afford to vs. yes", shoes_other_reason_vs_yes = "Shoes: other reasons vs. yes",
            pocket_money_cannot_afford_vs_yes = "Small sum for oneself: cannot afford to vs. yes",
            pocket_money_other_reason_vs_yes = "Small sum for oneself: other reasons vs. yes",
            cannot_afford_protein_meal_vs_can = "Cannot afford a meal with meat, chicken or fish vs. can",
            living_alone_vs_with_others = "Living alone vs. with others",
            no_meeting_vs_meeting = "Does not get together monthly vs. gets together")
stopifnot(setequal(names(d37_ad), d37$contrast))
d37_blok <- list(person = 1:3, health = 5:10, hardship = c(4, 11:20), meal = 21, living = 22, meeting = 23)
ts6 <- do.call(rbind, lapply(names(d37_blok), function(b) {
  rbind(c(blok_ad[[b]], "", "", "", ""),
        do.call(rbind, lapply(d37_blok[[b]], function(i) {
          r <- d37[d37$contrast == names(d37_ad)[i], ]
          c(d37_ad[[i]], sayi(r$pct_reference, 1), sayi(r$pct_level, 1), tahmin_ga(r$diff_pp, r$lo, r$hi, 1), p_bicim(r$p))
        })))
}))
ts6 <- as.data.frame(ts6)
stopifnot(sum(ts6[[2]] != "") == nrow(d37))
ts6_grup <- which(ts6[[2]] == "")
tablo_yaz("son_model", "Differences in eating both fruit and vegetables every day associated with each variable at the last step of the block model, all older adults.",
          ts6, c("Comparison", "Reference, %", "Comparison level, %", "Difference, pp (95% CI)", "p"),
          notlar = c(paste0("n = 8998. Standardized percentages from the last step of the block model of ", oge$tablolar$basamaklar, ", with the five blocks and getting together monthly. Each row compares the level named first with the reference named after vs., with all other variables held at their observed values, and the difference is the first minus the reference. A row is not the size of a cause, because the adjustment set of this model was chosen only for the get-together comparison. Region is in the model but not shown."),
                     not_tanim(not_ga_kisa, not_pp)),
          girinti = setdiff(seq_len(nrow(ts6)), ts6_grup), grup = ts6_grup, oranlar = c(0.43, 0.12, 0.12, 0.23, 0.1), ek = TRUE)

d12 <- oku("12_sensitivity")
d13 <- oku("13_food_components")
d14 <- oku("14_additional_sensitivity")
d15 <- oku("15_reasons_all_personal_items")
d19 <- oku("19_one_older_person")
d20 <- oku("20_widowed_profiles")
d30 <- oku("30_couple_households")
sat <- function(etiket, s, n = "", holm = FALSE) c(etiket, n, tahmin_ga(s$diff_pp, s$lo, s$hi, 1), p_bicim(if (holm) s$p_holm else s$p))
n_shared <- tam_sayi(d17$people[d17$population == "shared"])
n_two <- sum(kisi$alone == 0 & kisi$hane_buyuklugu == 2)
n_three <- sum(kisi$alone == 0 & kisi$hane_buyuklugu >= 3)
n_one <- sum(kisi$alone == 0 & kisi$tek_yasli == 1)
n_wid <- sum(kisi$FB100 == 3)
n_wid_shared <- sum(kisi$FB100 == 3 & kisi$alone == 0)
n_wid_alone <- sum(kisi$FB100 == 3 & kisi$alone == 1)
stopifnot(n_wid_shared + n_wid_alone == n_wid)
ts7 <- rbind(
  sat("Primary model", d06, n_shared),
  c("Adjustment", "", "", ""),
  sat("Unadjusted", subset(d12, model == "unadjusted"), n_shared),
  sat("Age, sex, education, income fifth and region only", subset(d12, model == "minimal"), n_shared),
  sat("Primary model plus making ends meet, deprivation count and walking difficulty", subset(d12, model == "extended"), n_shared),
  sat("Primary model plus making ends meet, walking difficulty and four personal items (paid leisure excluded)", subset(d12, model == "extended_no_activity_item"), n_shared),
  sat("Primary model plus making ends meet, walking difficulty and all five personal items", subset(d14, model == "all_personal_items"), n_shared),
  sat("Fully adjusted model without paid leisure", subset(d24, analysis == "fully_adjusted_without_paid_leisure"), n_shared),
  sat("Income as a spline of equivalized income (inverse hyperbolic sine scale) instead of fifths", subset(d14, model == "income_spline"), n_shared),
  sat("Primary model plus tobacco use", subset(d14, model == "tobacco"), n_shared),
  c("Outcome", "", "", ""),
  sat("Eating both fruit and vegetables at most three times a week", subset(d12, model == "alternative_both_le_3_per_week"), n_shared),
  sat("Eating fruit every day", subset(d13, outcome == "fruit"), n_shared),
  sat("Eating vegetables or salad every day", subset(d13, outcome == "veg"), n_shared),
  c("Sample", "", "", ""),
  sat("Two-person households", subset(d14, model == "two_people"), tam_sayi(n_two)),
  sat("Households of three or more", subset(d14, model == "three_plus"), tam_sayi(n_three)),
  sat("Households with one older adult, primary model", subset(d19, model == "one_older_person"), tam_sayi(n_one)),
  sat("Households with one older adult, plus making ends meet, walking difficulty and all five personal items", subset(d19, model == "one_older_person_items"), tam_sayi(n_one)),
  sat("Couple-only households, primary model", subset(d30, model == "primary_model"), tam_sayi(d30$n[1])),
  sat("Couple-only households, fully adjusted model", subset(d30, model == "fully_adjusted_model"), tam_sayi(d30$n[1])),
  sat("Widowed, living with others", subset(d20, model == "widowed_core" & contrast == "shared_no_minus_shared_yes"), tam_sayi(n_wid_shared)),
  sat("Widowed, living alone", subset(d20, model == "widowed_core" & contrast == "alone_no_minus_alone_yes"), tam_sayi(n_wid_alone)),
  sat("Widowed, living alone minus living with others", subset(d20, model == "widowed_core" & contrast == "interaction_alone_minus_shared"), tam_sayi(n_wid)),
  c("Reasons, primary model plus making ends meet, walking difficulty and all five personal items", "", "", ""),
  sat(paste0(et$reason$financial, " minus gets together"), subset(d15, contrast == "financial_minus_yes"), n_shared, TRUE),
  sat(paste0(et$reason$other, " minus gets together"), subset(d15, contrast == "other_minus_yes"), n_shared, TRUE),
  sat(paste0(et$reason$financial, " minus ", tolower(et$reason$other)), subset(d15, contrast == "financial_minus_other"), n_shared, TRUE))
ts7 <- as.data.frame(ts7)
ts7_grup <- which(ts7[[2]] == "" & ts7[[3]] == "")
tablo_yaz("duyarlilik", "Sensitivity analyses of the difference in eating both fruit and vegetables every day between older adults who do not and who do get together monthly.",
          ts7, c("Analysis", "n", "Difference, pp (95% CI)", "p"),
          notlar = c(paste0("People living with others unless stated otherwise. Differences are does not minus gets together. Outcome and sample rows other than the widowed rows use the primary model unless another adjustment is named, except that household size is not an adjustment variable in two-person households, nor are marital status and household size in couple-only households. Widowed rows come from one model of all widowed older adults, adjusted for age, sex, education, income fifth, region, chronic illness and activity limitation; n is the number of widowed people in each living arrangement, and in the last of these rows, which is the difference between the two differences, all widowed people. Tobacco use enters as not at all, less than daily or daily in the past 12 months. For the outcome eating both at most three times a week, a positive difference means that rare eating is more common among those who do not get together. For the three reason contrasts, p values are Holm-adjusted and confidence intervals are not adjusted for multiple comparisons; the unadjusted p values are ",
                            paste(p_bicim(d15$p[match(c("financial_minus_yes", "other_minus_yes", "financial_minus_other"), d15$contrast)]), collapse = ", "), ", in the order shown."),
                     not_tanim(not_birincil, not_tam, not_kisisel, not_sayim,
                               paste0("couple-only households, households of two spouses only (", oge$tablolar$akis, ")"), not_ga_kisa, not_pp)),
          girinti = setdiff(seq_len(nrow(ts7)), c(1, ts7_grup)), grup = ts7_grup, oranlar = c(0.57, 0.08, 0.25, 0.1), ek = TRUE)

d28 <- oku("28_bmi_22_or_less")
grup28 <- c(below_criterion = "Not eating both fruit and vegetables every day", strict_criterion = "Eating both fruit and vegetables at most three times a week",
            no_meeting = "Does not get together monthly", everyone = "All older adults")
ts8 <- as.data.frame(do.call(rbind, lapply(names(grup28), function(k) {
  r <- d28[d28$group == k, ]
  c(grup28[[k]], tahmin_ga(r$pct, r$lo, r$hi, 1))
})))
tablo_yaz("bki", "Older adults with a body mass index of 22 kg/m² or less, by group.", ts8, c("Group", "BMI ≤ 22 kg/m², % (95% CI)"),
          notlar = c("Weighted percentages among older adults with a plausible BMI; fewer than 20 people with implausible reported height, weight or BMI were excluded.",
                     not_tanim("BMI, body mass index from reported height and weight", not_ga_kisa)),
          ilk_oran = 0.6, ek = TRUE)

d38 <- oku("38_support_cells")
d38f <- oku("38_support_fitted")
model_ad <- c("reason models" = "Reasons for not getting together", "block model" = "Block model",
              "primary model" = "Primary model", "sex model" = "Rows for women and men",
              "couple households" = "Couple-only households")
deg_ad <- c(meet = "getting together", reason = "reason", homebound = "does not leave home", living = "living arrangement",
            mar = "marital status", size = "household size", HB030 = "region", edu = "education", sexmeet = "sex and getting together",
            FY060 = "paid leisure", FY020 = "clothes", FY030 = "shoes", FY070 = "small sum for oneself",
            FY080 = "internet", HE090 = "meal with meat, chicken or fish", strain = "making ends meet", walk = "walking difficulty")
capraz <- function(s) paste(vapply(strsplit(s, " x ")[[1]], function(v) deg_ad[[v]], ""), collapse = " × ")
fit_ad <- c(primary_model = "Primary model", fully_adjusted_model = "Fully adjusted model", reason_primary = "Reasons, primary model",
            reason_fully_adjusted = "Reasons, fully adjusted model", four_profiles = "Four-profile model", block_model_last_step = "Last step of the block model",
            sex_primary = "Rows for women and men", couple_households = "Couple-only households")
ts9 <- as.data.frame(rbind(
  c("Smallest cell of each cross-tabulation", "", ""),
  do.call(rbind, lapply(seq_len(nrow(d38)), function(i)
    c(paste0(model_ad[[d38$model[i]]], ": ", capraz(d38$variables[i]),
             if (d38$model[i] == "block model" && d38$variables[i] == "living x mar") " (marital status not in the model)" else ""),
      paste0(d38$min_cell[i], if (isTRUE(suppressWarnings(as.numeric(d38$min_cell[i])) < 50)) "†" else ""),
      d38$cells_below_20[i]))),
  c("Fitted probabilities", "Range, %", "% outside 5–95"),
  do.call(rbind, lapply(seq_len(nrow(d38f)), function(i)
    c(fit_ad[[d38f$model[i]]], paste0(sayi(100 * d38f$min_fitted[i], 1), "–", sayi(100 * d38f$max_fitted[i], 1)),
      sayi(d38f$pct_fitted_outside_05_95[i], 2))))))
ts9_grup <- c(1, nrow(d38) + 2)
tablo_yaz("destek", "Smallest cells and range of fitted probabilities by model.", ts9,
          c("Model and variables", "Smallest cell, n", "Cells with fewer than 20"),
          notlar = c("Smallest cell, the smallest unweighted number of people in any cell of the cross-tabulation of the two variables named in the row, shown as <20 when fewer than 20; % outside 5–95, weighted share of people with a fitted probability below 5% or above 95%. All models converged with no inestimable coefficients.",
                     not_tanim(not_birincil, not_tam,
                               "reasons, the primary or fully adjusted model with getting together replaced by its three responses (gets together monthly, cannot afford to, other reasons)",
                               not_dort, not_son_adim,
                               "rows for women and men, the primary model with sex and getting together combined into four groups",
                               "couple-only households, the primary model without marital status and household size, fitted in households of two spouses only"),
                     "† 20–49 people."),
          girinti = setdiff(seq_len(nrow(ts9)), ts9_grup), grup = ts9_grup, ilk_oran = 0.56, ek = TRUE)

d32 <- oku("32_design_effect")
d39 <- oku("39_minimum_detectable_difference")
d18 <- read.csv(file.path(sonuc, "18_main_bootstrap.csv"))
s10_ad <- list(
  "Primary model" = c(primary_model_difference = "All people living with others", women_primary = "Women", men_primary = "Men",
                      women_minus_men_difference = "Women minus men",
                      reason_financial_minus_yes = paste0(et$reason$financial, " minus gets together"),
                      reason_other_minus_yes = paste0(et$reason$other, " minus gets together"),
                      reason_financial_minus_other = paste0(et$reason$financial, " minus ", tolower(et$reason$other))),
  "Fully adjusted model" = c(fully_adjusted_difference = "All people living with others", women_fully_adjusted = "Women",
                             men_fully_adjusted = "Men", women_minus_men_fully_adjusted = "Women minus men",
                             reason_financial_minus_yes_fully_adjusted = paste0(et$reason$financial, " minus gets together"),
                             reason_other_minus_yes_fully_adjusted = paste0(et$reason$other, " minus gets together"),
                             reason_financial_minus_other_fully_adjusted = paste0(et$reason$financial, " minus ", tolower(et$reason$other))),
  "Four-profile model, all older adults" = c(
    four_profiles_living_with_others = "Does not minus gets together, living with others",
    four_profiles_living_alone = "Does not minus gets together, living alone",
    interaction_alone_minus_shared = "Difference in differences, living alone minus living with others",
    living_arrangement_gets_together = "Living alone minus living with others, among those who get together",
    living_arrangement_does_not = "Living alone minus living with others, among those who do not",
    living_arrangement_average = "Living alone minus living with others, average of the two",
    shared_no_minus_alone_yes = "Living with others and does not minus living alone and gets together"),
  "Other models" = c(block_model_last_step = "Last step of the block model, does not minus gets together",
                     couple_households = "Couple-only households, primary model",
                     couple_households_fully_adjusted = "Couple-only households, fully adjusted model",
                     one_older_person_households = "Households with one older adult, primary model"))
stopifnot(setequal(unlist(lapply(s10_ad, names)), d39$estimate))
carpan <- function(m) if (m < 1) "—" else sayi(m, if (m < 10) 2 else 1)
ts10 <- do.call(rbind, lapply(names(s10_ad), function(blok) rbind(c(blok, rep("", 7)),
  do.call(rbind, lapply(names(s10_ad[[blok]]), function(e) {
    r <- d39[d39$estimate == e, ]
    a1 <- d32[d32$estimate == e & d32$variance_multiplier == 1, ]
    stopifnot(nrow(r) == 1, nrow(a1) == 1, abs(a1$se_pp - r$se_pp) < 1e-9)
    c(s10_ad[[blok]][[e]], tahmin_ga(r$diff_pp, a1$lo, a1$hi, 1), p_bicim(r$p_shown), sayi(r$se_pp, 2), sayi(r$mde_pp, 1),
      vapply(2:3, function(f) {
        s <- d32[d32$estimate == e & d32$variance_multiplier == f, ]
        aralik(s$lo, s$hi, 1)
      }, ""), carpan(r$multiplier_to_zero))
  })))))
ts10 <- as.data.frame(ts10)
ts10_grup <- which(ts10[[2]] == "")
tablo_yaz("tasarim", "Precision, minimum detectable differences and confidence intervals under larger design effects.", ts10,
          c("Estimate", "Difference, pp (95% CI)", "p", "SE, pp", "Minimum detectable difference, pp", "Variance × 2", "Variance × 3",
            "Variance multiplier at which the 95% CI reaches zero"),
          ust = list(values = c("", "", "", "", "", "95% CI, pp", ""), colwidths = c(1, 1, 1, 1, 1, 2, 1)),
          notlar = c(paste0("Differences in eating both fruit and vegetables every day, in percentage points (pp), with 95% CIs accounting for clustering within households; rows for women, men and reasons are those of ", oge$tablolar$fark,
                            ", and the four-profile model is that of ", oge$figurler$siklik, ". For the three reason contrasts in each model, p values are Holm-adjusted, whereas their confidence intervals and multipliers are not adjusted for multiple comparisons; all other p values are unadjusted."),
                     "Minimum detectable difference, 2.80 × SE, the smallest difference that a two-sided test at the 5% level detects with 80% power. The survey is a two-stage stratified cluster sample, but strata and primary sampling units are not released, so the clustered variance was multiplied by 2 and by 3 (SE × 1.41 and × 1.73) as scenarios for larger design effects. The last column is (difference / (1.96 × SE))², the multiplier of the variance at which the 95% CI would first include zero; — when the interval already includes zero.",
                     paste("Rows for women and men use the primary or fully adjusted model without sex; couple-only households use them without marital status and household size.",
                           not_tanim("SE, standard error accounting for clustering within households", not_birincil, not_tam, not_dort, not_son_adim,
                                     paste0("couple-only households, households of two spouses only (", oge$tablolar$akis, ")"))),
                     paste0("In a household bootstrap of the primary model run independently in Python (", tam_sayi(d18$B), " replicates), the difference, in pp with a percentile 95% CI, was ",
                            tahmin_ga(d18$estimate_pp, d18$lo, d18$hi, 1), ".")),
          girinti = setdiff(seq_len(nrow(ts10)), ts10_grup), grup = ts10_grup,
          yatay = TRUE, oranlar = c(0.31, 0.13, 0.06, 0.06, 0.1, 0.1, 0.1, 0.14), ek = TRUE)

paket_rol <- data.frame(
  paket = c("stats", "splines", "parallel", "officer", "flextable", "writexl", "readxl", "jsonlite"),
  rol = c("Weighted logistic models (glm, quasibinomial), Wald tests", "Natural cubic splines for age and income",
          "Household bootstrap of block shares", "Word tables", "Word tables", "Spreadsheet of tables",
          "Reading the spreadsheet back for checking", "Labels and number file"))
py_paket <- tryCatch(fromJSON(sub("^Paketler ", "", grep("^Paketler", readLines(file.path(sonuc, "python_ortam.txt"), encoding = "UTF-8"), value = TRUE))),
                     error = function(e) list())
py_surum <- sub("^Python ([0-9.]+).*$", "\\1", grep("^Python", readLines(file.path(sonuc, "python_ortam.txt"), encoding = "UTF-8"), value = TRUE)[1])
ts11 <- rbind(
  c("R", paste0(R.version$major, ".", R.version$minor), "Data management, models, tables"),
  do.call(rbind, lapply(seq_len(nrow(paket_rol)), function(i)
    c(paste0("  ", paket_rol$paket[i]), as.character(packageVersion(paket_rol$paket[i])), paket_rol$rol[i]))),
  c("Python", py_surum, "Independent bootstrap of the primary model; figures"),
  do.call(rbind, lapply(names(py_paket), function(p)
    c(paste0("  ", p), py_paket[[p]], switch(p, numpy = "Arrays and matrix algebra", pandas = "Data frames", pyarrow = "Reading the data file",
                                             patsy = "Spline basis", scipy = "Logistic function", threadpoolctl = "Single-thread linear algebra",
                                             matplotlib = "Figures", fonttools = "Static instances of the figure font", ""))))
)
ts11 <- as.data.frame(ts11)
ts11[[1]] <- trimws(ts11[[1]])
tablo_yaz("yazilim", "Software and packages.", ts11, c("Software or package", "Version", "Role"),
          notlar = c("Random seeds were 20261222 for the cross-validation splits and bootstrap of block shares and 20261213 for the independent household bootstrap."),
          girinti = setdiff(seq_len(nrow(ts11)), which(ts11[[1]] %in% c("R", "Python"))), oranlar = c(0.28, 0.14, 0.58), sol = c(1L, 3L), ek = TRUE)

sayfa_sirasi <- vapply(names(kitap), function(ad) as.numeric(sub("^Table S?", "", ad)) + if (grepl("^Table S", ad)) 100 else 0, numeric(1))
kitap <- kitap[order(sayfa_sirasi)]
xlsx_yol <- file.path(sonuc, "tablolar_tumu.xlsx")
write_xlsx(kitap, xlsx_yol, col_names = FALSE, format_headers = FALSE)
parca_yolu <- function(taban, hedef) {
  if (startsWith(hedef, "/")) return(sub("^/", "", hedef))
  p <- character(0)
  for (s in strsplit(file.path(taban, hedef), "/", fixed = TRUE)[[1]]) {
    if (s == "..") p <- head(p, -1) else if (s != "." && nzchar(s)) p <- c(p, s)
  }
  paste(p, collapse = "/")
}
parcalar <- unzip(xlsx_yol, list = TRUE)$Name
xml_oku <- function(ad) {
  bag <- unz(xlsx_yol, ad, encoding = "UTF-8")
  on.exit(close(bag))
  paste(readLines(bag, warn = FALSE), collapse = "")
}
ozellik <- function(x, ad) sub(paste0("^", ad, '="'), "", sub('"$', "", regmatches(x, gregexpr(paste0(ad, '="[^"]*"'), x))[[1]]))
eksik_parca <- unlist(lapply(grep("\\.rels$", parcalar, value = TRUE), function(r) {
  x <- xml_oku(r)
  kayitlar <- regmatches(x, gregexpr("<Relationship [^>]*>", x))[[1]]
  ic <- kayitlar[!grepl('TargetMode="External"', kayitlar)]
  taban <- sub("/?_rels/[^/]+$", "", r)
  hedef <- vapply(ic, function(k) parca_yolu(taban, ozellik(k, "Target")), "", USE.NAMES = FALSE)
  setdiff(hedef, parcalar)
}))
tur <- xml_oku("[Content_Types].xml")
eksik_tur <- setdiff(sub("^/", "", ozellik(tur, "PartName")), parcalar)
geri_okuma <- vapply(names(kitap), function(sh) {
  okunan <- as.data.frame(read_excel(xlsx_yol, sheet = sh, col_names = FALSE, col_types = "text", .name_repair = "minimal"))
  okunan[is.na(okunan)] <- ""
  csv <- read.csv(sub("\\.docx$", ".csv", tablolar_listesi[[sh]]$dosya), header = FALSE, colClasses = "character",
                  na.strings = character(0), fileEncoding = "UTF-8", check.names = FALSE)
  govde <- okunan[-(1:2), seq_len(ncol(csv)), drop = FALSE]
  ncol(okunan) == ncol(csv) && nrow(govde) == nrow(csv) && all(as.matrix(govde) == as.matrix(csv)) &&
    okunan[1, 1] == paste0(sh, ". ", tablolar_listesi[[sh]]$baslik)
}, TRUE)
writeLines(c(paste0("Parça sayısı: ", length(parcalar)),
             paste0("İlişki hedefi olup arşivde olmayan parça: ", length(eksik_parca)),
             paste0("İçerik türlerinde adı geçip arşivde olmayan parça: ", length(eksik_tur)),
             paste0("readxl ile geri okunan sayfa: ", length(geri_okuma), "; csv ile aynı olan: ", sum(geri_okuma))),
           file.path(den, "xlsx_denetim.txt"), useBytes = TRUE)
stopifnot(length(eksik_parca) == 0, length(eksik_tur) == 0, all(geri_okuma), length(geri_okuma) == length(tablolar_listesi))

atif <- c("R ve paket atıfları (citation())", "")
for (p in c("base", paket_rol$paket)) {
  atif <- c(atif, paste0("== ", p, " ", if (p == "base") R.version.string else as.character(packageVersion(p)),
                         " — ", if (p == "base") "R language and environment" else paket_rol$rol[paket_rol$paket == p]),
            format(citation(p), style = "text"), "")
}
atif <- c(atif, "Python paketleri (sürümler python_ortam.txt dosyasında)", paste0(names(py_paket), " ", unlist(py_paket)))
writeLines(enc2utf8(atif), file.path(sonuc, "paket_atiflari.txt"), useBytes = TRUE)
writeLines(enc2utf8(capture.output(sessionInfo())), file.path(sonuc, "sessionInfo.txt"), useBytes = TRUE)

sayilar <- list()
kayit_ekle <- function(dosya, rol, kimlik = NULL) {
  d <- oku(dosya)
  kim <- if (is.null(kimlik)) names(d)[vapply(d, is.character, TRUE)] else kimlik
  for (i in seq_len(nrow(d))) {
    anahtar <- paste(c(dosya, if (length(kim)) unlist(d[i, kim]) else i), collapse = ".")
    deger <- as.list(d[i, setdiff(names(d), kim), drop = FALSE])
    sayilar[[anahtar]] <<- c(list(role = rol, source = paste0("Results/", dosya, ".csv")), deger)
  }
}
rol_listesi <- list(
  "02_profiles_raw" = "descriptive", "04_reasons_shared_raw" = "descriptive",
  "05_main_standardized" = "primary model", "06_main_difference" = "primary model",
  "07_reason_standardized" = "reasons, primary model", "08_reason_omnibus" = "reasons, primary model",
  "09_reason_posthoc" = "reasons, primary model", "10_four_profiles_standardized" = "four profiles",
  "11_four_profiles_contrasts" = "four profiles", "12_sensitivity" = "sensitivity", "13_food_components" = "sensitivity",
  "14_additional_sensitivity" = "sensitivity", "15_reasons_all_personal_items" = "sensitivity", "16_support" = "diagnostic",
  "17_flow" = "sample flow", "19_one_older_person" = "sensitivity", "20_widowed_profiles" = "sensitivity",
  "21_reason_full_omnibus" = "sensitivity", "22_reason_alternative_margins" = "sensitivity", "23_eligibility" = "sample flow",
  "24_fully_adjusted" = "fully adjusted model", "24_fully_adjusted_reason_omnibus" = "fully adjusted model",
  "25_living_arrangement_differences" = "four profiles", "26_who_is_asked" = "application", "26_who_is_asked_context" = "application",
  "27_gp_contact" = "application", "28_bmi_22_or_less" = "application", "29_barrier_profile" = "descriptive",
  "30_couple_households" = "sensitivity", "30_couple_households_flow" = "sample flow", "31_women_and_men" = "subgroup",
  "31_women_and_men_standardized" = "subgroup", "32_design_effect" = "uncertainty", "33_six_personal_items" = "sensitivity",
  "34_external_check" = "external check", "35_meeting_difference_by_step" = "block model", "36_block_shares" = "block model",
  "37_last_model_variables" = "block model", "38_support_fitted" = "diagnostic", "39_minimum_detectable_difference" = "uncertainty",
  "40_linearity_tests" = "diagnostic", "40_linearity_comparison" = "diagnostic", "41_curve_difference_range" = "curves",
  "43_frequency_distribution" = "descriptive", "01_living_with_others_among_no_monthly_meeting" = "context",
  "24_fully_adjusted_standardized" = "fully adjusted model", "38_support_cells" = "diagnostic",
  "44_table1_values" = "descriptive")
kimlikler <- list("16_support" = "no_meeting", "32_design_effect" = c("estimate", "variance_multiplier"),
                  "34_external_check" = c("item", "population"), "39_minimum_detectable_difference" = "estimate",
                  "01_living_with_others_among_no_monthly_meeting" = "year", "38_support_cells" = c("model", "variables"),
                  "44_table1_values" = c("characteristic", "profile"))
for (f in names(rol_listesi)) kayit_ekle(f, rol_listesi[[f]], kimlikler[[f]])
stopifnot(!anyDuplicated(names(sayilar)))
b18 <- read.csv(file.path(sonuc, "18_main_bootstrap.csv"))
sayilar[["18_main_bootstrap"]] <- c(list(role = "independent check", source = "Results/18_main_bootstrap.csv"), as.list(b18))
writeLines(toJSON(sayilar, auto_unbox = TRUE, digits = NA, pretty = TRUE, na = "null"), file.path(sonuc, "sayilar.json"), useBytes = TRUE)
writeLines(vapply(names(tablolar_listesi), function(k) paste0(k, "\t", tablolar_listesi[[k]]$dosya, "\t", tablolar_listesi[[k]]$baslik), ""),
           file.path(den, "tablo_listesi.txt"), useBytes = TRUE)
if (exists("adim")) adim("Tablolar yazıldı: ", length(tablolar_listesi), " tablo, ", length(sayilar), " sayı kaydı")
