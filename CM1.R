# eksplorasi_sakila.R
library(DBI)
library(ggplot2)
library(dplyr)

# load data yang sudah disimpan
load("sakila_data.RData")

# cek struktur data
head(payment)
head(rental)
head(inventory)
head(film)
head(film_category)
head(category)

# gabung tabel untuk revenue per genre
query_revenue <- payment |>
  left_join(rental, by = "rental_id") |>
  left_join(inventory, by = "inventory_id") |>
  left_join(film_category, by = "film_id") |>
  left_join(category, by = "category_id") |>
  group_by(name) |>
  summarise(total_revenue = sum(amount, na.rm = TRUE)) |>
  arrange(desc(total_revenue))

query_revenue

# Analisis statistik - statistik deskriptif revenue
summary(query_revenue$total_revenue)

# rata-rata dan standar deviasi
mean(query_revenue$total_revenue)
sd(query_revenue$total_revenue)

# 1. Identifikasi genre di atas vs di bawah rata-rata
rata2 <- mean(query_revenue$total_revenue)

query_revenue <- query_revenue |>
  mutate(status = ifelse(total_revenue > rata2, "Di atas rata-rata", "Di bawah rata-rata"))

query_revenue

# 2. Proporsi (%) tiap genre dari total revenue
query_revenue <- query_revenue |>
  mutate(proporsi = round(total_revenue / sum(total_revenue) * 100, 2))

query_revenue

# 3. Jumlah film tiap genre
jumlah_film <- film_category |>
  left_join(category, by = "category_id") |>
  group_by(name) |>
  summarise(jumlah_film = n()) |>
  arrange(desc(jumlah_film))

jumlah_film

# 4. Gabungkan jumlah film ke query_revenue
query_revenue <- query_revenue |>
  left_join(jumlah_film, by = "name")

query_revenue

# Bar chart dengan label proporsi
ggplot(query_revenue, aes(x = reorder(name, -total_revenue), y = total_revenue)) +
  geom_bar(stat = "identity", fill = "#DB7F8E", alpha = 0.85) +
  geom_text(aes(label = paste0(proporsi, "%")), vjust = -0.5, size = 3) +
  theme_minimal() +
  labs(title = "Total Revenue per Genre Film",
       x = "Genre",
       y = "Total Revenue (USD)") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Scatter plot revenue vs jumlah film
ggplot(query_revenue, aes(x = jumlah_film, y = total_revenue, label = name)) +
  geom_point(color = "#DB7F8E", size = 3) +
  geom_text(vjust = -0.8, size = 3) +
  theme_minimal() +
  labs(title = "Hubungan Jumlah Film dan Total Revenue per Genre",
       x = "Jumlah Film",
       y = "Total Revenue (USD)")

# Bar chart horizontal warna berdasarkan status
ggplot(query_revenue, aes(x = reorder(name, total_revenue), 
                          y = total_revenue, 
                          fill = status)) +
  geom_bar(stat = "identity", alpha = 0.85) +
  scale_fill_manual(values = c("Di atas rata-rata" = "#DB7F8E", 
                               "Di bawah rata-rata" = "#9DA3A4")) +
  coord_flip() +
  theme_minimal() +
  labs(title = "Status Revenue Genre terhadap Rata-Rata",
       x = "Genre",
       y = "Total Revenue (USD)",
       fill = "Status")