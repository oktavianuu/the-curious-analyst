```R
# Siapkan datanya
data_plot_laki <- siapkan_data_kurva(curve_table_bw_male)

# Buat plotnya
plot_laki <- buat_plot_jurnal(
  df_titik = df_male_clean, 
  nama_kolom_x = "age", 
  nama_kolom_y = "bw", 
  hasil_siapkan_data = data_plot_laki,
  batas_y_maks = 25, 
  jarak_y = 5
)

# Tampilkan dan simpan
print(plot_laki)
ggsave("Figure_Male.tiff", plot = plot_laki, width = 7.5, height = 5.5, dpi = 300)
```
