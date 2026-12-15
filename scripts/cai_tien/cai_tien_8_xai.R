# Buoc 8: Giai thich mo hinh (XAI) cho bo chon khoang cua OSP-TSP (M4 Yearly).
#
# Doi tuong giai thich: 4 bien the cua nhan "min": lgbcls, lgbreg, xgbcls, xgbreg
# (nhan "mean" khong chay; chi khac cach gan nhan, dac trung dau vao giong nhau).
# Cac mo hinh duoc huan luyen lai giong chay_osp() trong cai_tien_chung.R.
#
# Ba goc nhin:
#   1. Do quan trong toan cuc cua thu vien (Gain/Cover/Frequency) - phu, de doi chieu.
#   2. TreeSHAP (tinh san trong lightgbm/xgboost, predict(type = "contrib")): dong gop cua tung dac trung
#      vao dau ra mo hinh tren cac chuoi kiem tra; kem giai thich cuc bo cho vai chuoi.
#      Mo hinh phan loai: SHAP rieng cho tung khoang 1..5. Mo hinh hoi quy: SHAP cua chi so khoang
#      (duong = day chon khoang muon hon, tuc bo nhieu du lieu dau hon).
#   3. Do quan trong hoan vi (permutation) do bang MASE cua OSP: xao tron mot dac trung tren tap
#      kiem tra, MASE tang bao nhieu.
#
# Khong chay lai du bao 20 diem; goi chuan_bi() trong cai_tien_chung.R (doc datalist da luu).
# Ket qua: results/cai_tien/yearly/xai_*.csv va xai_*.png

THU_MUC_KHO <- "D:/osp-tsp-tieuluan"
source(file.path(THU_MUC_KHO, "scripts", "cai_tien", "cai_tien_chung.R"))

MO_HINH   <- c("ets", "thetaf")                       # mo hinh du bao co so
BIEN_THE  <- c("lgbcls", "lgbreg", "xgbcls", "xgbreg")
SO_LAN_HOAN_VI <- 10
set.seed(2026)

# predict goc cua stats (compat.R doi predict cua lightgbm thanh vector, o day can giu nguyen dang)
pr <- function(mh, X, type = "response") stats::predict(mh, X, type = type)
ghi_csv <- function(x, ten) write.csv(x, file.path(thu_muc_ra, ten), row.names = FALSE)

# ghep cac bang khac so cot (phan loai co 5 cot khoang, hoi quy co 1 cot chi so): cot thieu dien NA
rbind_dien <- function(ds) {
  cot <- unique(unlist(lapply(ds, names)))
  do.call(rbind, lapply(ds, function(x) { x[setdiff(cot, names(x))] <- NA; x[cot] }))
}

# ---------- huan luyen ----------
# [HAM] huan_luyen(bt, hoc, nhan_hoc): huan luyen lai 1 bien the giong chay_osp.
#   Rieng xgbcls dung multi:softprob (cung cay nhu softmax) de lay duoc SHAP va xac suat.
huan_luyen <- function(bt, hoc, nhan_hoc) {
  switch(bt,
    lgbcls = lgb.train(data = lgb.Dataset(hoc, label = nhan_hoc), nrounds = 100,
                       params = list(objective = "multiclass", num_class = M, metric = "multi_logloss", verbose = -1)),
    lgbreg = lgb.train(data = lgb.Dataset(hoc, label = nhan_hoc), nrounds = 100, params = list(verbose = -1)),
    # softprob (khong phai softmax): cung cay nhu softmax nhung tra xac suat, nen type = "contrib"/"raw" hoat dong
    xgbcls = xgboost::xgb.train(params = list(objective = "multi:softprob", num_class = M),
                                data = xgb.DMatrix(hoc, label = nhan_hoc), nrounds = 100, verbose = 0),
    xgbreg = xgboost::xgb.train(params = list(), data = xgb.DMatrix(hoc, label = nhan_hoc),
                                nrounds = 100, verbose = 0))
}

# xgboost 3.x: thu lan luot cach goi moi (type = ...) va cach goi cu (predcontrib / outputmargin),
# chi nhan ket qua du dai (tranh truong hop thu vien bo qua tham so va tra ve nhan lop)
pr_xgb <- function(mh, X, loai, K, p) {
  n <- nrow(X)
  can <- if (loai == "contrib") n * K * (p + 1) else n * K
  cach <- if (loai == "contrib") list(
    function() stats::predict(mh, X, type = "contrib"),
    function() stats::predict(mh, X, predcontrib = TRUE)) else list(
    function() stats::predict(mh, X, type = "raw"),
    function() stats::predict(mh, X, outputmargin = TRUE))
  for (f in cach) {
    r <- try(f(), silent = TRUE)
    if (!inherits(r, "try-error") && length(r) >= can) return(r)
  }
  stop("xgboost khong tra ", loai, " du kich thuoc (can ", can, "): gui lai ket qua str() cho Claude")
}

# khoang (1..m) ma mo hinh chon cho tung dong cua X, giong chay_osp()
khoang_cua <- function(bt, mh, X) {
  switch(bt,
    lgbcls = max.col(ma_tran_xac_suat(pr(mh, X), nrow(X), M), ties.method = "first"),
    xgbcls = max.col(ma_tran_xac_suat(pr(mh, X), nrow(X), M), ties.method = "first"),
    round5(as.numeric(pr(mh, X)) + 1))   # lgbreg, xgbreg
}

# ---------- chuan hoa dau ra SHAP ve mang (chuoi x (dac trung + hang so) x dau ra) ----------
# Cach xep cot cua predict(type = "contrib") khac nhau giua thu vien/phien ban, nen thu cac cach
# xep co the va chi nhan cach nao thoa tinh cong tinh: tong dong gop = diem tho cua mo hinh.
chuan_hoa_shap <- function(contrib, raw, n, p, K, dung_sai = 1e-4) {
  ung_vien <- list()
  if (is.list(contrib) && !is.array(contrib)) {
    ung_vien$danh_sach <- array(unlist(lapply(contrib, as.matrix)), dim = c(n, p + 1, length(contrib)))
  } else if (length(dim(contrib)) == 3) {
    d3 <- dim(contrib)
    if (all(d3 == c(n, p + 1, K))) ung_vien$mang_3d <- contrib
    if (all(d3 == c(n, K, p + 1))) ung_vien$mang_3d_doi <- aperm(contrib, c(1, 3, 2))
  } else {
    contrib <- as.matrix(contrib)
    if (ncol(contrib) == K * (p + 1)) {
      ung_vien$lop_truoc     <- array(contrib, dim = c(n, p + 1, K))                    # cac khoi theo lop
      ung_vien$dac_trung_truoc <- aperm(array(contrib, dim = c(n, K, p + 1)), c(1, 3, 2)) # cac khoi theo dac trung
    }
  }
  raw_uv <- if (K == 1) list(matrix(as.numeric(raw), n, 1)) else list(
    if (is.matrix(raw) && all(dim(raw) == c(n, K))) raw else matrix(as.numeric(raw), n, K),
    matrix(as.numeric(raw), n, K, byrow = TRUE))
  for (ten in names(ung_vien)) for (r in raw_uv) {
    a <- ung_vien[[ten]]
    if (!all(dim(a)[c(1, 3)] == c(n, K))) next
    tong <- apply(a, c(1, 3), sum)
    # xgboost (multi:softprob) co the tra xac suat thay vi diem tho: khi do so sanh softmax(tong dong gop) voi xac suat
    if (K > 1 && all(abs(rowSums(r) - 1) < 1e-4)) { e <- exp(tong - apply(tong, 1, max)); tong <- e / rowSums(e) }
    lech <- max(abs(tong - r))
    if (lech < dung_sai) {
      cat("  SHAP: cach xep cot =", ten, "| lech cong tinh toi da =", signif(lech, 3), "\n")
      return(a)
    }
  }
  stop("Khong tim duoc cach xep cot SHAP thoa tinh cong tinh: kiem tra phien ban thu vien")
}

# [HAM] ve_nhieu_bang(): ve 4 bieu do cot ngang (8 dac trung lon nhat) cho 4 bien the vao 1 file PNG
ve_nhieu_bang <- function(ds, ten_tep, tieu_de, nhan_x) {
  png(file.path(thu_muc_ra, ten_tep), width = 1400, height = 900, res = 120)
  par(mfrow = c(2, 2), mar = c(4.5, 9, 3, 1), oma = c(0, 0, 2, 0))
  for (ten in names(ds)) {
    v <- sort(ds[[ten]], decreasing = TRUE)[1:min(8, length(ds[[ten]]))]
    barplot(rev(v), horiz = TRUE, las = 1, col = "grey40", main = ten, xlab = nhan_x)
  }
  mtext(tieu_de, outer = TRUE, font = 2)
  dev.off()
}

# ============================ chay cho tung mo hinh co so ============================
# ---- VONG LAP CHINH ----
#   Moi mo hinh co so (ETS, Theta) x 4 bien the: kiem tra khop chuan_bi(), do quan trong cua thu vien,
#   SHAP (toan cuc, huong tac dong, cuc bo), hoan vi theo MASE; ghi CSV va PNG.
for (ten_mh in MO_HINH) {
  d <- chuan_bi(ten_mh)
  hoc      <- as.matrix(feat[index == 1, ])
  tat_ca   <- as.matrix(feat)
  kiem_tra <- as.matrix(feat[test_idx, ])
  p <- ncol(kiem_tra); ten_dt <- colnames(kiem_tra)
  nhan_hoc <- as.numeric(d$nhan$min[index == 1])

  b_toan_cuc <- list(); b_shap <- list(); b_huong <- list(); b_cuc_bo <- list(); b_hoan_vi <- list()
  shap_ve <- list(); hoan_vi_ve <- list()

  for (bt in BIEN_THE) {
    cat("\n--", toupper(ten_mh), "/", bt, "--\n")
    mh <- huan_luyen(bt, hoc, nhan_hoc)

    # kiem tra: mo hinh huan luyen lai cho cung du doan khoang voi chay_osp() trong chuan_bi()
    khop <- mean(khoang_cua(bt, mh, tat_ca) == d$osp$min$du_doan[, bt])
    cat("  Ty le du doan khoang trung voi chuan_bi():", round(khop, 4), "\n")
    if (khop < 0.99) warning(bt, ": mo hinh huan luyen lai khac ban trong chuan_bi(); XAI chi dung cho mo hinh vua huan luyen")

    # --- 1. do quan trong cua thu vien ---
    imp <- if (startsWith(bt, "lgb")) as.data.frame(lgb.importance(mh, percentage = TRUE)) else as.data.frame(xgb.importance(model = mh))
    b_toan_cuc[[bt]] <- data.frame(mo_hinh = ten_mh, bien_the = bt, imp[, c("Feature", "Gain", "Cover", "Frequency")])

    # --- 2. SHAP ---
    K <- if (grepl("cls", bt)) M else 1
    ten_dau_ra <- if (K == 1) "chi_so_khoang" else paste0("khoang_", 1:M)
    if (startsWith(bt, "xgb")) {
      contrib <- pr_xgb(mh, kiem_tra, "contrib", K, p)
      raw     <- pr_xgb(mh, kiem_tra, "raw", K, p)
    } else {
      contrib <- pr(mh, kiem_tra, type = "contrib")
      raw     <- pr(mh, kiem_tra, type = "raw")
    }
    shap <- chuan_hoa_shap(contrib, raw, nt, p, K)
    shap_dt <- shap[, 1:p, , drop = FALSE]
    tb_td <- matrix(apply(abs(shap_dt), c(2, 3), mean), nrow = p, dimnames = list(ten_dt, ten_dau_ra))
    bang <- data.frame(mo_hinh = ten_mh, bien_the = bt, dac_trung = ten_dt, tb_td,
                       shap_tb = rowMeans(tb_td), row.names = NULL)
    b_shap[[bt]] <- bang[order(-bang$shap_tb), ]
    shap_ve[[bt]] <- setNames(bang$shap_tb, bang$dac_trung)

    # huong tac dong (tuong quan hang Spearman giua gia tri dac trung va SHAP; chi mo ta, khong phai nhan qua)
    cot_huong <- if (K == 1) 1 else c(1, M)
    b_huong[[bt]] <- do.call(rbind, lapply(1:p, function(f) {
      r <- sapply(cot_huong, function(k) if (sd(kiem_tra[, f]) == 0 || sd(shap[, f, k]) == 0) NA else
        suppressWarnings(cor(kiem_tra[, f], shap[, f, k], method = "spearman")))
      data.frame(mo_hinh = ten_mh, bien_the = bt, dac_trung = ten_dt[f],
                 dau_ra = ten_dau_ra[cot_huong], rho = r, row.names = NULL)
    }))

    # giai thich cuc bo: mot chuoi dai dien cho moi khoang duoc chon (toi da 3 khoang pho bien nhat)
    khoang_kt <- khoang_cua(bt, mh, kiem_tra)
    cat("  Phan bo khoang du doan tren tap kiem tra:\n"); print(table(khoang_kt))
    pho_bien <- as.integer(names(sort(table(khoang_kt), decreasing = TRUE)))[1:min(3, length(unique(khoang_kt)))]
    b_cuc_bo[[bt]] <- do.call(rbind, lapply(pho_bien, function(k) {
      a <- which(khoang_kt == k)[1]
      kk <- if (K == 1) 1 else k
      dg <- shap[a, 1:p, kk]
      o <- order(-abs(dg))[1:min(5, p)]
      data.frame(mo_hinh = ten_mh, bien_the = bt, chuoi = chuoi[[test_idx[a]]]$st, khoang_du_doan = k,
                 dac_trung = ten_dt[o], gia_tri = signif(kiem_tra[a, o], 4), shap = signif(dg[o], 4), row.names = NULL)
    }))

    # --- 3. hoan vi theo MASE cua OSP ---
    mase_osp <- function(X) tb_huu_han(mase_chuoi(du_bao_chon(d, khoang_cua(bt, mh, X)), d$real_t, d$sc_t))
    co_so <- mase_osp(kiem_tra)
    cat("  MASE cua OSP tren tap kiem tra =", round(co_so, 4), "\n")
    hv <- do.call(rbind, lapply(1:p, function(f) {
      dm <- replicate(SO_LAN_HOAN_VI, { X <- kiem_tra; X[, f] <- sample(X[, f]); mase_osp(X) - co_so })
      data.frame(mo_hinh = ten_mh, bien_the = bt, dac_trung = ten_dt[f], MASE_goc = co_so,
                 tang_MASE_tb = mean(dm), do_lech_chuan = sd(dm), row.names = NULL)
    }))
    b_hoan_vi[[bt]] <- hv[order(-hv$tang_MASE_tb), ]
    hoan_vi_ve[[bt]] <- setNames(hv$tang_MASE_tb, hv$dac_trung)
  }

  ghi_csv(do.call(rbind, b_toan_cuc), paste0("xai_do_quan_trong_thu_vien_", ten_mh, ".csv"))
  ghi_csv(rbind_dien(b_shap),         paste0("xai_shap_toan_cuc_", ten_mh, ".csv"))
  ghi_csv(do.call(rbind, b_huong),    paste0("xai_huong_tac_dong_", ten_mh, ".csv"))
  ghi_csv(do.call(rbind, b_cuc_bo),   paste0("xai_giai_thich_cuc_bo_", ten_mh, ".csv"))
  ghi_csv(do.call(rbind, b_hoan_vi),  paste0("xai_hoan_vi_mase_", ten_mh, ".csv"))

  # bang so sanh 4 bien the: ti trong SHAP (dac trung / tong) va thu hang, de xem co nhat quan khong
  ti_trong <- sapply(shap_ve, function(v) v / sum(v))
  hang <- apply(-ti_trong, 2, rank, ties.method = "min")
  so_sanh <- data.frame(mo_hinh = ten_mh, dac_trung = ten_dt,
                        setNames(as.data.frame(round(ti_trong, 4)), paste0("ti_trong_", BIEN_THE)),
                        setNames(as.data.frame(hang), paste0("hang_", BIEN_THE)), row.names = NULL)
  so_sanh <- so_sanh[order(rowMeans(hang)), ]
  ghi_csv(so_sanh, paste0("xai_so_sanh_4_bien_the_", ten_mh, ".csv"))

  ve_nhieu_bang(shap_ve, paste0("xai_shap_", ten_mh, ".png"),
                paste0("Trung binh |SHAP| cua tung dac trung (", toupper(ten_mh), ")"), "Trung binh |SHAP|")
  ve_nhieu_bang(hoan_vi_ve, paste0("xai_hoan_vi_", ten_mh, ".png"),
                paste0("MASE tang khi xao tron dac trung (", toupper(ten_mh), ")"), "Muc tang MASE")
}

cat("\nXong. Kiem tra cac tep xai_*.csv va xai_*.png trong", thu_muc_ra, "\n")
