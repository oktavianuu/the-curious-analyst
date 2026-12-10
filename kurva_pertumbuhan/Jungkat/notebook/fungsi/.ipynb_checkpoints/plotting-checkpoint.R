library(patchwork)
library(ggplot2)
library(tidyr)
library(tidyverse)


# Fungsi untuk membersihkan dan merapikan data kurva
prepare_data <- function(tabel_mentah) {
  # 1. Standarisasi nama kolom agar seragam (kolom 1 jadi 'x_var', sisanya persentil)
  colnames(tabel_mentah) <- c("x_var", "P3", "P15", "P50", "P85", "P97")
  
  # 2. Ubah format dari Wide ke Long
  kurva_long <- tabel_mentah %>%
    pivot_longer(
      cols = starts_with("P"),
      names_to = "Percentile",
      values_to = "y_var"
    )
  
  # 3. Urutkan level persentil
  kurva_long$Percentile <- factor(kurva_long$Percentile, 
                                  levels = c("P97", "P85", "P50", "P15", "P3"))
  
  # 4. Deteksi otomatis nilai X (usia) maksimal untuk posisi label teks
  x_maksimal <- max(kurva_long$x_var, na.rm = TRUE)
  label_akhir <- kurva_long %>% filter(x_var == x_maksimal)
  
  # 5. Kembalikan kedua dataframe dalam bentuk list
  return(list(
    long_data = kurva_long,
    labels = label_akhir
  ))
}


# Fungsi untuk menggambar kurva standar akademik
plotting <- function(
    df_titik,              # Data sebaran anak (misal: df_male_clean)
    nama_kolom_x,          # Nama kolom X di df_titik (misal: "age")
    nama_kolom_y,          # Nama kolom Y di df_titik (misal: "bw")
    hasil_siapkan_data,    # List output dari fungsi siapkan_data_kurva()
    judul_sumbu_x = "Age (months)",
    judul_sumbu_y = "Body weight (kg)",
    batas_y_maks = 25,     # Batas maksimal sumbu Y
    jarak_y = 5            # Jarak antar angka di sumbu Y (breaks)
) {
  
  # Ekstrak data dari input list
  df_kurva <- hasil_siapkan_data$long_data
  df_label <- hasil_siapkan_data$labels
  
  # Definisi Estetika (Disimpan di dalam fungsi)
  warna_jurnal <- c("P97"="#B2182B", "P85"="#EF8A62", "P50"="#2166AC", "P15"="#EF8A62", "P3"="#B2182B")
  tipe_garis   <- c("P97"="dashed", "P85"="dotdash", "P50"="solid", "P15"="dotdash", "P3"="dashed")
  tebal_garis  <- c("P97"=0.8, "P85"=0.8, "P50"=1.2, "P15"=0.8, "P3"=0.8)
  
  # Membangun Plot
  p <- ggplot() +
    # Lapis 1: Sebaran Data Titik (Gunakan .data[[...]] untuk memanggil string sebagai kolom variabel)
    geom_point(data = df_titik, aes(x = .data[[nama_kolom_x]], y = .data[[nama_kolom_y]]), 
               color = "#B0B0B0", alpha = 0.35, size = 1.2, shape = 16) +
    
    # Lapis 2: Garis Persentil
    geom_line(data = df_kurva, 
              aes(x = x_var, y = y_var, color = Percentile, linetype = Percentile, linewidth = Percentile, group = Percentile)) +
    
    # Lapis 3: Label teks di ujung garis
    geom_text(data = df_label, 
              aes(x = x_var + 1, y = y_var, label = Percentile, color = Percentile), 
              hjust = 0, size = 3.5, fontface = "bold", show.legend = FALSE) +
    
    # Lapis 4: Skala Manual
    scale_color_manual(values = warna_jurnal) +
    scale_linetype_manual(values = tipe_garis) +
    scale_linewidth_manual(values = tebal_garis) +
    
    # Lapis 5: Penyesuaian Sumbu Dinamis
    scale_x_continuous(breaks = seq(0, 60, by = 6), limits = c(0, 65), expand = c(0.02, 0)) +
    scale_y_continuous(breaks = seq(0, batas_y_maks, by = jarak_y), expand = c(0.05, 0)) +
    
    # Lapis 6: Label Sumbu
    labs(x = judul_sumbu_x, y = judul_sumbu_y) +
    
    # Lapis 7: Tema Jurnal
    theme_classic(base_size = 12, base_family = "sans") + 
    theme(
      legend.position = "none",
      axis.line = element_line(color = "black", linewidth = 0.5),
      axis.ticks = element_line(color = "black", linewidth = 0.5),
      axis.ticks.length = unit(0.2, "cm"),
      axis.title.x = element_text(color = "black", margin = margin(t = 10)),
      axis.title.y = element_text(color = "black", margin = margin(r = 10)),
      axis.text = element_text(color = "black", size = 10),
      plot.margin = margin(t = 20, r = 20, b = 15, l = 15)
    )
  
  return(p)
}

# Fungsi fleksibel untuk menggabungkan N plot (2, 4, 6, dsb)
gabung_plot <- function(..., ncol = NULL, nrow = NULL) {
  # 1. Tangkap semua plot yang dimasukkan
  plots <- list(...)
  
  # 2. Jika input berupa list plot
  if (length(plots) == 1 && is.list(plots[[1]]) && !inherits(plots[[1]], "gg")) {
    plots <- plots[[1]]
  }
  
  # 3. Gabungkan plot secara otomatis menggunakan wrap_plots
  combined_plot <- wrap_plots(plots, ncol = ncol, nrow = nrow) + 
    plot_annotation(
      tag_levels = 'A', # Otomatis melabeli A, B, C, D, E, F...
      theme = theme(
        plot.tag = element_text(face = "bold", size = 14)
      )
    )
  
  return(combined_plot)
}