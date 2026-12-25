eksi_isareti <- "−"
aralik_cizgisi <- "–"

yuvarla <- function(x, d) {
  x <- as.numeric(x)
  out <- rep(NA_real_, length(x))
  ok <- is.finite(x)
  if (!any(ok)) return(out)
  s <- sprintf("%.14e", abs(x[ok]))
  rakam <- paste0(substr(s, 1, 1), substr(s, 3, 16))
  us <- as.integer(substring(s, 18))
  k <- us + 1L + d
  r <- numeric(length(s))
  for (i in seq_along(s)) {
    if (k[i] >= 15L) {
      r[i] <- as.numeric(s[i])
    } else if (k[i] >= 0L) {
      tut <- if (k[i] > 0L) as.numeric(substr(rakam[i], 1L, k[i])) else 0
      if (as.integer(substr(rakam[i], k[i] + 1L, k[i] + 1L)) >= 5L) tut <- tut + 1
      r[i] <- tut / 10^d
    }
  }
  out[ok] <- sign(x[ok]) * r
  out
}

sayi <- function(x, d = 1) {
  x <- as.numeric(x)
  r <- yuvarla(x, d)
  out <- formatC(abs(r), format = "f", digits = d, big.mark = "")
  tam <- sub("\\..*$", "", out)
  buyuk <- !is.na(r) & nchar(tam) >= 5
  if (any(buyuk)) out[buyuk] <- formatC(abs(r[buyuk]), format = "f", digits = d, big.mark = ",")
  out <- paste0(ifelse(!is.na(r) & r < 0, eksi_isareti, ""), out)
  out[is.na(x)] <- ""
  out
}

tam_sayi <- function(n) sayi(n, 0)

sinir <- function(x, d, bos = 0) {
  out <- sayi(x, d)
  for (k in which(!is.na(x) & yuvarla(x, d) == bos & x != bos)) {
    dd <- d
    while (yuvarla(x[k], dd) == bos && dd < d + 6) dd <- dd + 1
    out[k] <- sayi(x[k], dd)
  }
  out
}

aralik <- function(l, u, d = 1, bos = 0) {
  l <- as.numeric(l)
  u <- as.numeric(u)
  ls <- sinir(l, d, bos)
  us <- sinir(u, d, bos)
  ayrac <- ifelse(startsWith(ls, eksi_isareti) | startsWith(us, eksi_isareti), " to ", aralik_cizgisi)
  out <- paste0(ls, ayrac, us)
  out[is.na(l) | is.na(u)] <- ""
  out
}

tahmin_ga <- function(e, l, u, d = 1, bos = 0) {
  out <- paste0(sinir(as.numeric(e), d, bos), " (", aralik(l, u, d, bos), ")")
  out[is.na(e)] <- ""
  out
}

p_bicim <- function(p) {
  p <- as.numeric(p)
  out <- ifelse(p < 0.001, "<0.001", sayi(p, 3))
  out[is.na(p)] <- ""
  out
}

sinama_degerleri <- c(0.05, -0.05, 0.45, 1.05, 0.0425, 0.155, -0.155, 9.995, 0.0049, -0.0349, 1234.5, 12345.65, 0.95, 99.95, 2.675, 0.125, 1.0002, -2.5)
sinama_metni <- function() {
  out <- unlist(lapply(sinama_degerleri, function(x) vapply(0:3, function(d) sayi(x, d), "")))
  c(out, aralik(-3.05, -0.029, 1), aralik(0.0425, 1.0002, 2, 1), aralik(-0.05, 0.05, 1), tahmin_ga(0.0425, 0.0049, 0.155, 2), tahmin_ga(-0.000798, -0.0912, 0.1355, 2))
}
