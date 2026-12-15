# Huan luyen lai mo hinh 23 dac trung (17 tsfeatures + 6 diem gay), LUU mo hinh, nhan va chi so chia tap de phan tich XAI.
# Cach dung: dat file nay vao scripts/cai_tien/, sua THU_MUC_KHO neu can, roi chay source() file nay.
# Dieu kien: da co results/cai_tien/yearly/diem_gay_dac_trung_yearly.csv va datalist.RData cua dan Yearly (nhu khi chay cai_tien_4b).
# Ket qua: results/cai_tien/yearly/xai23/ (mo hinh .rds, .ubj, .txt; nhan; chia tap; MASE kiem tra).
if (!exists("THU_MUC_KHO")) THU_MUC_KHO <- "D:/osp-tsp-tieuluan"
source(file.path(THU_MUC_KHO, "scripts", "cai_tien", "cai_tien_chung.R"))   # chi nap ham va du lieu
options(width = 200)

# Doc 6 dac trung diem gay va ghep voi 17 dac trung -> 23 cot
ma_chuoi <- sapply(chuoi, function(l) l$st)
tep_gay <- file.path(thu_muc_ra, paste0("diem_gay_dac_trung_", tolower(BO), ".csv"))
stopifnot(file.exists(tep_gay))
tam <- read.csv(tep_gay, check.names = FALSE)
stopifnot(nrow(tam) == so_chuoi, identical(as.character(tam$chuoi), as.character(ma_chuoi)))
gay <- tam[, -1, drop = FALSE]
gay <- gay[, colSums(!is.na(gay)) > 0, drop = FALSE]      # giong cai_tien_4b: bo cot toan NA
feat23 <- cbind(feat, gay)                                 # feat = 17 cot tsfeatures (da cat 6 cot thoi gian)
cat("So cot dac trung:", ncol(feat23), "\n")
stopifnot(nrow(feat23) == so_chuoi)

# Luu chia tap va ten cot de buoc XAI doc lai
ra <- file.path(thu_muc_ra, "xai23")
dir.create(ra, recursive = TRUE, showWarnings = FALSE)
write.csv(data.frame(chuoi = ma_chuoi, index = index), file.path(ra, "chia_tap_yearly.csv"), row.names = FALSE)
writeLines(colnames(feat23), file.path(ra, "ten_cot_23.txt"))

# huan luyen 8 mo hinh nhu tac gia (giong chay_osp), luu mo hinh, tra ve khoang du doan cho moi chuoi
huan_luyen_luu <- function(feat, nhan, index, m, thu_muc, tien_to) {
  hoc <- as.matrix(feat[index == 1, ])
  tat_ca <- as.matrix(feat)
  dall <- xgb.DMatrix(data = tat_ca)
  so_chuoi <- nrow(feat)
  kq <- list()
  for (loai in c("min", "mean")) {
    tl <- nhan[[loai]][index == 1]
    dxr <- xgb.DMatrix(data = hoc, label = as.matrix(tl))
    dxc <- xgb.DMatrix(data = hoc, label = as.numeric(tl))
    dlr <- lgb.Dataset(data = hoc, label = as.matrix(tl))
    dlc <- lgb.Dataset(data = hoc, label = as.numeric(tl))
    xgb_reg <- xgboost(data = dxr, nround = 100)
    xgb_cl  <- xgboost(data = dxc, nround = 100, objective = "multi:softmax", num_class = m)
    lgb_reg <- lgb.train(data = dlr, nrounds = 100)
    lgb_cl  <- lgb.train(data = dlc, nrounds = 100,
                         params = list(objective = "multiclass", num_class = m, metric = "multi_logloss"))
    mo_hinh <- list(xgbreg = xgb_reg, xgbcls = xgb_cl, lgbreg = lgb_reg, lgbcls = lgb_cl)
    for (ten in names(mo_hinh)) {
      f <- file.path(thu_muc, paste0(tien_to, "_", ten, "_", loai))
      saveRDS(mo_hinh[[ten]], paste0(f, ".rds"))
      tryCatch({
        if (grepl("^xgb", ten)) xgb.save(mo_hinh[[ten]], paste0(f, ".ubj"))
        else lgb.save(mo_hinh[[ten]], paste0(f, ".txt"))
      }, error = function(e) cat("Khong luu duoc dinh dang goc:", f, "-", conditionMessage(e), "\n"))
    }
    xgbreg <- predict(xgb_reg, dall)
    xgbcls <- predict(xgb_cl, dall)
    lgbreg <- predict(lgb_reg, tat_ca)
    P_lgb  <- ma_tran_xac_suat(predict(lgb_cl, tat_ca), so_chuoi, m)
    lgbcls <- max.col(P_lgb, ties.method = "first") - 1
    kq[[loai]] <- cbind(xgbcls = xgbcls + 1, xgbreg = round5(xgbreg + 1),
                        lgbcls = lgbcls + 1, lgbreg = round5(lgbreg + 1))
  }
  kq
}

kq_tat_ca <- NULL
for (ten_mh in c("ets", "thetaf")) {
  cat("\n==========", toupper(ten_mh), "==========\n")
  dl <- doc_mot_doi_tuong(file.path(thu_muc_vao, paste0(TIEN_TO, "_", ten_mh, "_datalist.RData")))
  predh <- dl[[2]]
  stopifnot(dim(predh)[1] == so_chuoi, dim(predh)[2] == M, dim(predh)[3] == N, dim(predh)[4] == H)

  # Nhan tinh bang MASE mau so co dinh (giong cai_tien_4b)
  MASE_moi <- array(NA_real_, dim = dim(predh)[1:3])
  for (k in 1:so_chuoi) for (i in 1:M) for (j in 1:N)
    MASE_moi[k, i, j] <- mean(abs(real_xx[k, ] - predh[k, i, j, ])) / scale_x[k]
  nhan <- gan_nhan(MASE_moi)
  write.csv(data.frame(chuoi = ma_chuoi, index = index, nhan_min = nhan$min, nhan_mean = nhan$mean),
            file.path(ra, paste0("nhan_", ten_mh, "_yearly.csv")), row.names = FALSE)

  # Luu MASE cua 5 khoang tren tap kiem tra va khoang Tran (dung cho phan chon dung / chon sai)
  fc_ts <- du_bao_khoang(predh)[test_idx, , , drop = FALSE]
  real_t <- real_xx[test_idx, , drop = FALSE]; sc_t <- scale_x[test_idx]
  mase_kh <- sapply(1:M, function(i) mase_chuoi(fc_ts[, i, ], real_t, sc_t))
  colnames(mase_kh) <- paste0("mase_khoang", 1:M)
  write.csv(data.frame(chuoi = ma_chuoi[test_idx], mase_kh, khoang_tran = apply(mase_kh, 1, which.min)),
            file.path(ra, paste0("mase_khoang_", ten_mh, "_yearly.csv")), row.names = FALSE)

  # Huan luyen 8 mo hinh 23 dac trung va luu file mo hinh
  out <- huan_luyen_luu(feat23, nhan, index, M, ra, paste0("Y_", ten_mh, "_23"))

  for (loai in c("min", "mean")) {
    dd <- out[[loai]][test_idx, , drop = FALSE]
    for (mh in colnames(dd)) {
      fc <- t(sapply(1:nt, function(a) fc_ts[a, dd[a, mh], ]))
      kq_tat_ca <- rbind(kq_tat_ca, data.frame(mo_hinh = ten_mh, nhan = loai, bien_the = mh,
                                               MASE = tb_huu_han(mase_chuoi(fc, real_t, sc_t))))
    }
  }
}
write.csv(kq_tat_ca, file.path(ra, "mase_kiem_tra_23_dac_trung.csv"), row.names = FALSE)

# doi chieu voi ket qua cai_tien_4b da luu: MASE phai gan nhu trung nhau
tep_cu <- file.path(thu_muc_ra, paste0("ket_qua_diem_gay_", tolower(BO), ".csv"))
if (file.exists(tep_cu)) {
  cu <- read.csv(tep_cu, check.names = FALSE)
  cu <- cu[cu$nhom == "Cai tien: + diem gay", ]
  cu$bien_the <- sub(" \\+ diem gay$", "", cu$phuong_phap)
  so <- merge(kq_tat_ca, cu[, c("mo_hinh", "nhan", "bien_the", "MASE_moi")], by = c("mo_hinh", "nhan", "bien_the"))
  so$lech <- so$MASE - so$MASE_moi
  print(so, row.names = FALSE, digits = 5)
  cat("\nLech toi da so voi ket_qua_diem_gay:", signif(max(abs(so$lech)), 3), "(nen < 0.005)\n")
} else {
  print(kq_tat_ca, row.names = FALSE, digits = 5)
}
cat("\nXong. Gui lai thu muc:", ra, "\n")
