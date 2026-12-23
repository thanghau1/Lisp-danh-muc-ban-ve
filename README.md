# DMBV: LISP lập danh mục bản vẽ

LISP cho ZWCAD / AutoCAD: quét chọn các khung bản vẽ, tự tạo bảng danh mục bản vẽ.

## Cài đặt

1. Tải [DMBV.lsp](DMBV.lsp).
2. Trong CAD gõ `APPLOAD` và chọn file `DMBV.lsp`. Thêm vào Startup Suite nếu muốn tự nạp mỗi lần mở CAD.

## Lệnh

| Lệnh | Lệnh tắt mặc định | Chức năng |
|---|---|---|
| `DMBV` | `DM` | Lập danh mục từ các khung bản vẽ được quét chọn |
| `DMBVGOP` | `DMG` | Gộp nhiều bảng danh mục thành một và đánh lại STT |

## Cách dùng DMBV

1. Gõ `DMBV`, bảng thiết lập hiện ra. Chọn block khung, chữ số hiệu và vùng chữ tên bản vẽ ngay trên một khung mẫu.
2. Chọn khổ giấy và tỷ lệ của khung danh mục, rồi bấm OK.
3. Quét vùng bản vẽ rồi Enter. Lệnh kiểm tra STT thiếu, trùng, sai thứ tự và hỏi có đánh lại không.
4. Chọn điểm đặt khung danh mục.

Chữ TCVN3 (ABC) được tự chuyển sang Unicode. Thông số được lưu cho lần chạy sau.
