# 🌤️ Weather Dashboard

Weather Dashboard là một ứng dụng Shiny hiển thị thông tin thời tiết hiện tại và dự báo 5 ngày cho bất kỳ thành phố nào trên thế giới. Ứng dụng sử dụng API từ OpenWeatherMap và giao diện hiện đại với `bs4Dash`.

## 🚀 Tính năng

- 🌍 Tìm kiếm thành phố để xem thời tiết
- 🗺️ Bản đồ tương tác - nhấn để xem thời tiết tại vị trí bất kỳ
- 🌡️ Hiển thị nhiệt độ, cảm giác như, độ ẩm, gió, áp suất, tầm nhìn,...
- 📆 Dự báo 5 ngày kế tiếp (bao gồm hôm nay)
- 📈 Phân tích thời tiết bằng biểu đồ (nhiệt độ, độ ẩm, gió...)

## 🛠️ Công nghệ sử dụng

- Ngôn ngữ: **R**
- Framework: **Shiny**
- Giao diện: **bs4Dash**
- Bản đồ: **leaflet**
- Biểu đồ: **ggplot2**, **plotly**
- Dữ liệu thời tiết: **OpenWeatherMap API**

## ▶️ Cách chạy ứng dụng

1. Tải code về hoặc clone từ GitHub:
   ```bash
   git clone https://github.com/NxThnh/weather-dashboard.git

2.Mở app.R trong RStudio
3.Cài các package cần thiết (nếu chưa có):
  install.packages(c("shiny", "bs4Dash", "leaflet", "httr", "jsonlite", 
                   "dplyr", "lubridate", "ggplot2", "plotly", 
                   "tidyr", "rlang", "purrr"))

4.🔑 Lưu ý
Ứng dụng cần một API Key từ OpenWeatherMap.

Thay api_key <- "..." trong code bằng key của bạn.
👉 Đăng ký miễn phí tại: https://openweathermap.org/api

⭐ Góp ý
Nếu bạn thấy ứng dụng hữu ích, hãy để lại một ⭐ trên GitHub.
Mọi góp ý và đóng góp đều được hoan nghênh!

Hoặc vào link này để xem kết quả.
https://thanhnxhe186192.shinyapps.io/Lab_Weather_crawl/
