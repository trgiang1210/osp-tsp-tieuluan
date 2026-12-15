# Giai thich mo hinh chon khoang (M4 Yearly, nhan nho nhat, mo hinh 23 dac trung) bang TreeSHAP, hoan vi MASE, Spearman,
# va phan tich chuoi chon dung / chon sai. Ban R, tuong duong xai_23_dac_trung.py.
#
# Dau vao (da co sau khi chay cai_tien_8_xai_23_dac_trung.R):
#   results/cai_tien/yearly/xai23/  (mo hinh .ubj/.txt, ten_cot_23.txt, chia_tap_yearly.csv, mase_khoang_*_yearly.csv, mase_kiem_tra_23_dac_trung.csv)
#   results/tai_hien_yearly/Yearly_features_matrix.csv, results/cai_tien/yearly/diem_gay_dac_trung_yearly.csv
# Cach chay:  Rscript xai_23_dac_trung.R D:/osp-tsp-tieuluan      (hoac dat THU_MUC_KHO roi source())
# Can: goi xgboost (>= 3.0), lightgbm (>= 4.0)
# Ket qua: results/cai_tien/yearly/xai23_ket_qua_R/*.csv
# Luu y: SHAP, Spearman, chon dung/sai phai trung ban Python; hoan vi dung bo sinh so ngau nhien cua R nen lech nhe (cung thu tu, cung co so).
suppressMessages({library(xgboost); library(lightgbm)})
args <- commandArgs(trailingOnly = TRUE)
KHO <- if (length(args) >= 1) args[1] else if (exists("THU_MUC_KHO")) THU_MUC_KHO else "."
SEED <- 2026; SO_LAN_HOAN_VI <- 10; M <- 5
RD <- file.path(KHO, "results")
Z <- file.path(RD, "cai_tien", "yearly", "xai23")
OUT <- file.path(RD, "cai_tien", "yearly", "xai23_ket_qua_R")
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)

# ---- du lieu ----
cols <- readLines(file.path(Z, "ten_cot_23.txt")); cols <- cols[nzchar(cols)]
Fn <- length(cols)
f17 <- read.csv(file.path(RD, "tai_hien_yearly", "Yearly_features_matrix.csv"), check.names = FALSE)
f17 <- f17[, 2:(ncol(f17) - 6), drop = FALSE]            # bo cot chi so va 6 cot thoi gian chay (nhu tac gia)
g <- read.csv(file.path(RD, "cai_tien", "yearly", "diem_gay_dac_trung_yearly.csv"), check.names = FALSE)
chia <- read.csv(file.path(Z, "chia_tap_yearly.csv"))
stopifnot(identical(as.character(g$chuoi), as.character(chia$chuoi)))
X <- cbind(f17, g[, -1, drop = FALSE])
stopifnot(all(cols %in% colnames(X)))
X <- X[, cols, drop = FALSE]
te <- which(chia$index == 2)                              # tap kiem tra (30%)
Xt <- as.matrix(X[te, , drop = FALSE]); storage.mode(Xt) <- "double"; colnames(Xt) <- cols
n <- nrow(Xt)
cat("Tap kiem tra:", n, "chuoi;", Fn, "dac trung\n")

# ---- ham tro giup ----
# [HAM] round5 / ma_tran_xac_suat: giong cai_tien_chung.R (file nay chay doc lap, khong source file chung)
round5 <- function(x) pmin(pmax(round(x), 1), M)
ma_tran_xac_suat <- function(p, so_chuoi, so_lop) {
  if (is.matrix(p) && all(dim(p) == c(so_chuoi, so_lop))) return(p)
  p <- as.numeric(p); stopifnot(length(p) == so_chuoi * so_lop)
  Pa <- matrix(p, so_chuoi, so_lop, byrow = TRUE); Pb <- matrix(p, so_chuoi, so_lop)
  ok <- function(P) all(abs(rowSums(P) - 1) < 1e-4)
  if (ok(Pa)) Pa else if (ok(Pb)) Pb else stop("Khong ghep duoc ma tran xac suat")
}
# [HAM] tai_mo_hinh(base, k, loai): doc mo hinh da luu o buoc cai_tien_8_xai_23_dac_trung
tai_mo_hinh <- function(base, k, loai) {
  f <- file.path(Z, paste0("Y_", base, "_23_", k, "_", loai))
  if (grepl("^xgb", k)) xgb.load(paste0(f, ".ubj")) else lgb.load(paste0(f, ".txt"))
}
# [HAM] khoang_du_doan(b, k, df): khoang (1..5) ma mo hinh chon cho tung chuoi
khoang_du_doan <- function(b, k, df) {
  if (k == "xgbcls") as.integer(round(predict(b, df))) + 1L
  else if (k == "lgbcls") max.col(ma_tran_xac_suat(predict(b, df), nrow(df), M), ties.method = "first")
  else round5(predict(b, df) + 1)                         # xgbreg, lgbreg
}
# dua dong gop SHAP ve mang (chuoi x lop x (nf+1)); cot cuoi la gia tri nen. Tra ve NULL neu dang dau ra la khong dung.
chuan_hoa_shap <- function(cn, n, nf) {
  if (is.null(cn)) return(NULL)
  if (is.list(cn)) {
    K <- length(cn); a <- array(NA_real_, c(n, K, nf + 1))
    for (j in seq_len(K)) {
      m <- as.matrix(cn[[j]]); if (!all(dim(m) == c(n, nf + 1))) return(NULL)
      a[, j, ] <- m
    }
    return(a)
  }
  d <- dim(cn)
  if (length(d) == 2) {
    if (d[1] == n && d[2] %% (nf + 1) == 0) {               # cac lop noi tiep nhau theo cot
      K <- d[2] / (nf + 1); a <- array(NA_real_, c(n, K, nf + 1))
      for (j in seq_len(K)) a[, j, ] <- cn[, ((j - 1) * (nf + 1) + 1):(j * (nf + 1))]
      return(a)
    }
    return(NULL)
  }
  if (length(d) == 3) {
    i_n <- which(d == n)[1]; i_f <- which(d == nf + 1)[1]
    if (is.na(i_n) || is.na(i_f) || i_n == i_f) return(NULL)
    i_k <- setdiff(1:3, c(i_n, i_f))
    return(aperm(cn, c(i_n, i_k, i_f)))
  }
  NULL
}
# thu lan luot nhieu cach goi predict vi cac ban xgboost / lightgbm doi ten tham so
tree_shap <- function(b, k, df) {
  n <- nrow(df); nf <- ncol(df)
  thu <- list(
    function() predict(b, df, type = "contrib"),
    function() predict(b, df, predcontrib = TRUE),
    function() predict(b, df, type = "contrib", strict_shape = TRUE),
    function() predict(b, xgb.DMatrix(df), predcontrib = TRUE)
  )
  mo_ta <- character(0)
  for (i in seq_along(thu)) {
    if (i == 4 && !grepl("^xgb", k)) next
    r <- tryCatch(thu[[i]](), error = function(e) { mo_ta <<- c(mo_ta, paste0("cach ", i, ": loi ", conditionMessage(e))); NULL })
    a <- tryCatch(chuan_hoa_shap(r, n, nf), error = function(e) NULL)
    if (!is.null(a)) return(a)
    if (!is.null(r)) mo_ta <- c(mo_ta, paste0("cach ", i, ": ", class(r)[1], " kich thuoc ",
                                             paste(if (is.null(dim(r))) length(r) else dim(r), collapse = "x")))
  }
  stop("Khong lay duoc SHAP. Ket qua cac cach thu: ", paste(mo_ta, collapse = " | "))
}
# do lech toi da giua tong SHAP (+ gia tri nen) va dau ra tho cua mo hinh; Inf neu khong lay duoc dau ra tho
do_lech_tong_shap <- function(b, df, K, tong) {
  n <- nrow(df); tot <- Inf
  thu <- list(function() predict(b, df, type = "raw"), function() predict(b, df, outputmargin = TRUE),
              function() predict(b, df, rawscore = TRUE))
  for (f in thu) {
    r <- tryCatch(f(), error = function(e) NULL)
    if (is.null(r) || length(r) != n * K) next
    cand <- if (K == 1) list(matrix(as.numeric(r), n, 1))
            else list(matrix(as.numeric(r), n, K), matrix(as.numeric(r), n, K, byrow = TRUE))
    for (m in cand) tot <- min(tot, max(abs(tong - m)))
  }
  tot
}
# [HAM] mase_chon(Mm, iv): MASE trung binh khi moi chuoi dung khoang iv
mase_chon <- function(Mm, iv) { v <- Mm[cbind(seq_len(nrow(Mm)), iv)]; mean(v[is.finite(v)]) }

# ---- SHAP, hoan vi, Spearman cho tung mo hinh ----
set.seed(SEED)
# Moi mo hinh co so x 4 bien the: kiem tra tai lap, SHAP, Spearman, hoan vi (10 lan)
chk <- read.csv(file.path(Z, "mase_kiem_tra_23_dac_trung.csv"))
kq_kt <- list(); kq_shap <- list(); kq_hv <- list(); kq_sp <- list(); chon <- list(); Mmat <- list(); tran_ds <- list()
for (base in c("ets", "thetaf")) {
  mk <- read.csv(file.path(Z, paste0("mase_khoang_", base, "_yearly.csv")))
  Mm <- as.matrix(mk[, paste0("mase_khoang", 1:M)]); stopifnot(nrow(Mm) == n)
  Mmat[[base]] <- Mm; tran_ds[[base]] <- mk$khoang_tran
  for (k in c("xgbcls", "xgbreg", "lgbcls", "lgbreg")) {
    b <- tai_mo_hinh(base, k, "min")
    iv <- khoang_du_doan(b, k, Xt); m0 <- mase_chon(Mm, iv)
    ref <- chk$MASE[chk$mo_hinh == base & chk$nhan == "min" & chk$bien_the == k]
    kq_kt[[length(kq_kt) + 1]] <- data.frame(mo_hinh = base, bien_the = k, mase_R_moi = m0, mase_R_goc = ref, lech = m0 - ref)
    a <- tree_shap(b, k, Xt); K <- dim(a)[2]; sv <- a[, , 1:Fn, drop = FALSE]
    sai_lech <- do_lech_tong_shap(b, Xt, K, apply(a, c(1, 2), sum))
    if (!is.finite(sai_lech)) warning(sprintf("Khong kiem tra duoc tong SHAP voi dau ra mo hinh (%s %s)", base, k))
    else if (sai_lech > 1e-4) stop(sprintf("Tong SHAP khong khop dau ra mo hinh (%s %s): %g", base, k, sai_lech))
    s <- apply(abs(sv), 3, mean); share <- s / sum(s); hang <- rank(-share, ties.method = "first")
    sh5 <- if (grepl("cls$", k)) sv[, K, ] else sv[, 1, ]
    for (j in seq_len(Fn)) {
      f <- cols[j]
      kq_shap[[length(kq_shap) + 1]] <- data.frame(mo_hinh = base, bien_the = k, dac_trung = f, ti_trong_shap = share[j], hang = hang[j])
      x <- Xt[, f]; ok <- is.finite(x)
      r <- if (sum(ok) > 10 && sd(x[ok]) > 0 && sd(sh5[ok, j]) > 0) suppressWarnings(cor(x[ok], sh5[ok, j], method = "spearman")) else NA_real_
      kq_sp[[length(kq_sp) + 1]] <- data.frame(mo_hinh = base, bien_the = k, dac_trung = f, spearman = r)
      d <- numeric(SO_LAN_HOAN_VI)
      for (t in seq_len(SO_LAN_HOAN_VI)) {
        Xp <- Xt; Xp[, f] <- sample(Xp[, f]); d[t] <- mase_chon(Mm, khoang_du_doan(b, k, Xp)) - m0
      }
      kq_hv[[length(kq_hv) + 1]] <- data.frame(mo_hinh = base, bien_the = k, dac_trung = f, mase_tang = mean(d), sd = sd(d))
    }
    chon[[paste(base, k)]] <- iv
    cat(base, k, "MASE", round(m0, 5), "(R goc:", round(ref, 5), ") lech SHAP-tong:", signif(sai_lech, 2), "\n")
  }
}
ghi <- function(l, ten) write.csv(do.call(rbind, l), file.path(OUT, ten), row.names = FALSE)
ghi(kq_kt, "kiem_tra_tai_lap.csv"); ghi(kq_shap, "shap_toan_cuc_23.csv"); ghi(kq_hv, "hoan_vi_23.csv"); ghi(kq_sp, "spearman_23.csv")

# ---- chon dung / chon sai ----
# Phan tich loi bo tro (khong phai ky thuat XAI rieng): chon dung / chon sai, chi xgbcls va lgbcls.
#   AUC = 0,5 nghia la dac trung khong phan biet duoc chuoi chon dung va chon sai.
auc_ds <- list(); tt <- list()
for (base in c("ets", "thetaf")) {
  Mm <- Mmat[[base]]; tran <- tran_ds[[base]]; best <- Mm[cbind(seq_len(n), tran)]
  for (k in c("xgbcls", "lgbcls")) {
    iv <- chon[[paste(base, k)]]; sel <- Mm[cbind(seq_len(n), iv)]; dung <- iv == tran; sai <- !dung
    regret <- sel - best; r <- sort(regret[is.finite(regret) & sai], decreasing = TRUE)
    h <- data.frame(mo_hinh = base, bien_the = k, ty_le_dung = mean(dung), mase_chon = mean(sel, na.rm = TRUE),
                    mase_tran = mean(best, na.rm = TRUE), ty_le_chon_khoang5 = mean(iv == M), ty_le_tran_khoang5 = mean(tran == M),
                    ty_le_tong_ton_that_10pct_lon_nhat = sum(r[seq_len(length(r) %/% 10)]) / sum(r))
    for (i in 1:M) h[[paste0("mase_luon_chon_khoang", i)]] <- mean(Mm[, i], na.rm = TRUE)
    tt[[length(tt) + 1]] <- h
    for (f in cols) {
      x <- Xt[, f]; m <- is.finite(x)
      if (sum(m) < 100 || sd(x[m]) == 0) next
      u <- x[m & dung]; v <- x[m & sai]
      if (length(u) < 30 || length(v) < 30) next
      n1 <- length(u); n2 <- length(v); rk <- rank(c(u, v))
      auc <- (sum(rk[1:n1]) - n1 * (n1 + 1) / 2) / (n1 * n2)   # = U / (n1 n2), Mann-Whitney
      auc_ds[[length(auc_ds) + 1]] <- data.frame(mo_hinh = base, bien_the = k, dac_trung = f, auc_dung_vs_sai = auc,
                                                 median_dung = median(u), median_sai = median(v))
    }
  }
}
ghi(tt, "dung_vs_sai_tom_tat.csv"); ghi(auc_ds, "dung_vs_sai_auc.csv")

# ---- doi chieu voi ban Python (neu co) ----
py <- file.path(RD, "cai_tien", "yearly", "xai23_ket_qua")
if (dir.exists(py)) {
  for (ten in c("shap_toan_cuc_23.csv", "spearman_23.csv", "dung_vs_sai_tom_tat.csv", "hoan_vi_23.csv")) {
    if (!file.exists(file.path(py, ten))) next
    a1 <- read.csv(file.path(OUT, ten)); a2 <- read.csv(file.path(py, ten))
    so <- intersect(names(a1)[sapply(a1, is.numeric)], names(a2)[sapply(a2, is.numeric)])
    cat(sprintf("%-28s lech toi da R - Python: %s\n", ten, paste(sprintf("%s=%.2g", so, sapply(so, function(c) max(abs(a1[[c]] - a2[[c]]), na.rm = TRUE))), collapse = "; ")))
  }
}
cat("Xong. Ket qua trong:", OUT, "\n")
