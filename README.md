# osp-tsp-tieuluan

Tái hiện thực nghiệm bài báo **"Optimal starting point for time series forecasting"** (OSP-TSP). Tiểu luận môn Phân tích dữ liệu, ĐH Công nghệ – ĐHQGHN. Sinh viên: Nguyễn Trường Giang.

Kho không chép code tác giả; các script chạy code gốc từ bản clone riêng và so sánh với bài báo.

## Chuẩn bị

- Clone https://github.com/feng-li/forecasting-with-optimal-starting-point (commit `d4a393c`) vào `D:/forecasting-with-optimal-starting-point` (hoặc sửa biến `THU_MUC_TAC_GIA` trong script).
- R 4.6.1, xgboost 3.2.1.1, lightgbm 4.7.0. Cài thêm: `imputeTS`, `gratis`, `feasts`, `doParallel`, `cpm`, `jsonlite`.
- `scripts/compat.R` giúp code gốc chạy với xgboost 3.x và lightgbm 4.x.

Sửa tay trong code tác giả:

| File | Sửa |
|---|---|
| `Hourly/Hourly Feature extraction.r` | dòng 4, 6, 46: `Weekly` → `Hourly` |
| `Hourly/starting_point_ets.r` | dòng 100: `12,18` → `24,48` |
| `exchange_rate_M4.r`, `exchange_rate_Train_by_oneself.r` | thêm sau dòng 14: `data=as.data.frame(lapply(data, function(x) as.numeric(as.character(x))))` |
| `Imports_Train_by_oneself.r`, `exchange_rate_Train_by_oneself.r` | bỏ `#` dòng 169–172, 174–177, 184–187 |
| `m=10/Monthly/thetaf_opt_forecast.r` | dòng 30: `m=5` → `m=10` |

## Scripts

| Script | Bảng |
|---|---|
| `01`, `02`, `03`, `04` | 3, 5 |
| `05` | 10 |
| `07`, `08`, `09` | 7, 8, 9 |
| `10`, `11`, `13` (sửa `round5`) | 4 |
| `12`, `14` | 12 |
| `15` | 13 |
| `16` | 11 |
| `18` | Kiểm định chéo 10 phần cho Bảng 3, 5, 10 |

Cách chạy ghi trong chú thích của từng script.

## Lấy mẫu (`set.seed(2026)`)

| Bộ | Bảng 3, 4, 5 | Bảng 11 |
|---|---|---|
| Yearly | 23.000 (đủ) | 1.000 |
| Quarterly | 1.000 | 1.000 |
| Monthly | 1.000 | 500 |
| Weekly | 359 (đủ) | 359 (đủ) |
| Daily | 4.227 (đủ) | 500 |
| Hourly | 200 | 414 (đủ) |

Bảng 9 dùng 5 chuỗi GRATIS thay vì 50. Không tái hiện Bảng 6 và bước huấn luyện FFORMA.

## Kết quả

Trong `results/`; file `so_sanh_bang*.csv` đặt số tái hiện cạnh số bài báo. File `.RData` trung gian không được đưa lên do dung lượng.

## Phần cải tiến (`scripts/cai_tien/`, kết quả ở `results/cai_tien/`)

Bộ M4 Năm chạy trên toàn bộ 23.000 chuỗi; Quý và Tháng dùng mẫu 1.000 chuỗi (`set.seed(2026)`). Mọi script nạp `cai_tien_chung.R`: đọc dự báo đã lưu khi tái hiện (không chạy lại 20 dự báo mỗi chuỗi), chia 70/30 bằng `set.seed(100)` như tác giả, tính MASE với mẫu số cố định và huấn luyện 8 mô hình chọn khoảng. Thư mục `quarterly/` và `monthly/` là bản tương ứng cho hai tần suất còn lại.

### Các bước và thứ tự chạy

| Bước | Script | Nội dung | Kết quả chính (`results/cai_tien/yearly/`) |
|---|---|---|---|
| 1 | `cai_tien_1_mau_so.R` | Đánh giá lại với mẫu số MASE cố định; thêm mốc Random và Trần | `ket_qua_buoc1_yearly.csv`, `mase_theo_khoang_yearly.csv` |
| 2 | `cai_tien_2_ket_hop_mem.R` | Kết hợp mềm: trung bình dự báo của 5 khoảng theo xác suất lgbcls | `ket_qua_buoc2_yearly.csv` |
| 4b | `cai_tien_4b_diem_gay.R` | Thêm 6 đặc trưng điểm gãy (cửa sổ 5) | `diem_gay_dac_trung_yearly.csv`, `ket_qua_diem_gay_yearly.csv` |
| 3 | `cai_tien_3_giam_diem.R` | Giảm số điểm bắt đầu n = 4 → 2 (giữ điểm 1 và 3) | `ket_qua_giam_diem_yearly.csv` |
| 3b | `cai_tien_3b_giam_diem_dac_trung.R` | n = 2 kết hợp đặc trưng điểm gãy; cần chạy 4b trước | `ket_qua_giam_diem_dac_trung_yearly.csv` |
| 5 | `cai_tien_5_do_thoi_gian_n2.R` | Đo thời gian tạo nhãn n = 4 và n = 2 (1 lõi, mẫu 1.000 chuỗi) | `thoi_gian_do_n2_yearly.csv` |
| 6 | `cai_tien_6_song_song.R` | Song song hóa bước tạo nhãn (`parallel`, 5 lõi); cần chạy 5 trước | `thoi_gian_song_song_yearly.csv` |

### Giải thích mô hình chọn khoảng (XAI)

Dữ liệu Năm, nhãn nhỏ nhất, 4 biến thể (xgbcls, xgbreg, lgbcls, lgbreg) với ETS và Theta. Ba công cụ: TreeSHAP, hoán vị đặc trưng (đo bằng mức tăng MASE, 10 lần) và hệ số Spearman giữa giá trị đặc trưng và SHAP.

| Script | Nội dung | Kết quả |
|---|---|---|
| `cai_tien_8_xai.R` | XAI cho mô hình 17 đặc trưng tsfeatures | `results/cai_tien/yearly/xai_*.csv`, `xai_shap_*.png`, `xai_hoan_vi_*.png` |
| `cai_tien_8_xai_23_dac_trung.R` | Huấn luyện lại và lưu mô hình 23 đặc trưng (17 tsfeatures + 6 điểm gãy); kiểm tra MASE khớp kết quả bước 4b | `results/cai_tien/yearly/xai23/` |
| `xai_23_dac_trung.R` | XAI cho mô hình 23 đặc trưng, xếp hạng điểm gãy chung với đặc trưng gốc; phân tích lỗi bổ trợ (chuỗi chọn đúng / chọn sai, AUC; chỉ xgbcls, lgbcls). Chạy sau script trên | `results/cai_tien/yearly/xai23_ket_qua_R/` |

Chạy `xai_23_dac_trung.R`: `Rscript scripts/cai_tien/xai_23_dac_trung.R D:/osp-tsp-tieuluan`. File mô hình đã lưu (`xai23/Y_*`) không đưa lên kho vì có thể tạo lại bằng `cai_tien_8_xai_23_dac_trung.R`.

### Đã thử nhưng không đưa vào báo cáo

| Script | Nội dung |
|---|---|
| `cai_tien_4_catch22.R` | Thêm 22 đặc trưng catch22 |
| `cai_tien_7_doi_mo_hinh.R` | Đổi mô hình chọn khoảng sang Random Forest và glmnet (chỉ dữ liệu Năm) |

Script 1 và 2 vẫn tính kiểm định Wilcoxon (cột `p_wilcoxon`) nhưng báo cáo không dùng p-value.

Cần cài thêm: `tsfeatures`, `xgboost` (≥ 3.0), `lightgbm` (≥ 4.0); `Rcatch22`, `ranger`, `glmnet` chỉ cần cho hai script không đưa vào báo cáo.
