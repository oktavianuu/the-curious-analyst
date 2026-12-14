library(ggplot2)
library(ggrepel)
library(dplyr)

kurva_pertumbuhan <- function(
    df,
    who_source,
    local_source,
    raw_df = NULL,         # [NEW] Data frame observasi mentah (misal: male_antrho)
    raw_x = "age",         # [NEW] Nama kolom usia di raw_df
    raw_y = "bh",          # [NEW] Nama kolom variabel (misal: "bh") di raw_df
    show_raw = TRUE,       # [NEW] Toggle untuk menampilkan/menyembunyikan titik data
    raw_alpha = 0.25,      # [NEW] Transparansi titik agar tidak menutupi kurva
    raw_size = 1.2,        # [NEW] Ukuran titik observasi
    show_who = TRUE,
    show_local = TRUE,
    ylab,
    ylim = NULL,
    xlab = "Age (Years)",
    min_umur = NULL,
    max_umur = NULL,
    xbreaks = NULL,
    ybreaks = NULL,
    show_legend = FALSE,
    sex_label = NULL
) {
    
    if (!show_who && !show_local) {
        stop("Both 'show_who' and 'show_local' are FALSE. There is nothing to plot.")
    }

    # --- 1. Prepare Main Data ---
    plot_df <- df %>%
        mutate(
            Model = case_when(
                show_who & Source == who_source   ~ "Model Referensi WHO",
                show_local & Source == local_source ~ "Model Lokal",
                TRUE ~ NA_character_
            )
        ) %>%
        filter(!is.na(Model))

    if (!is.null(min_umur)) {
        plot_df <- plot_df %>% filter(age >= min_umur)
    }
    
    if (!is.null(max_umur)) {
        plot_df <- plot_df %>% filter(age <= max_umur)
    }

    plot_df$Z <- factor(plot_df$Z, levels = c("Z-2", "Z-1", "Z0", "Z1", "Z2"))

    # --- 1b. [NEW] Prepare Raw Observation Data ---
    plot_raw <- NULL
    if (show_raw && !is.null(raw_df)) {
        plot_raw <- raw_df %>%
            filter(!is.na(.data[[raw_x]]), !is.na(.data[[raw_y]]))
        
        if (!is.null(min_umur)) {
            plot_raw <- plot_raw %>% filter(.data[[raw_x]] >= min_umur)
        }
        if (!is.null(max_umur)) {
            plot_raw <- plot_raw %>% filter(.data[[raw_x]] <= max_umur)
        }
    }

    # --- 2. Prepare Label Data (Titik Ujung) ---
    label_target <- if (show_local) "Model Lokal" else "Model Referensi WHO"
    
    label_df <- plot_df %>%
        filter(Model == label_target) %>%
        group_by(Z) %>%
        slice_max(order_by = age, n = 1, with_ties = FALSE) %>%
        ungroup()

    # Sertakan rentang titik observasi jika ylim tidak ditentukan manual
    if (is.null(ylim)) {
        y_vals <- c(plot_df$Value, if (!is.null(plot_raw)) plot_raw[[raw_y]] else NULL)
        ylim <- range(y_vals, na.rm = TRUE)
    }

    # if (is.null(xbreaks)) {
        start_x <- if (!is.null(min_umur)) min_umur else min(plot_df$age, na.rm = TRUE)
        max_x <- if (!is.null(max_umur)) max_umur else ceiling(max(plot_df$age, na.rm = TRUE))
        # integers <- seq(ceiling(start_x), max_x, by = 1)
        # xbreaks <- unique(c(start_x, integers))

       if (is.null(xbreaks)) {
        xbreaks <- seq(ceiling(start_x), floor(max_x), by = 1)
    } 
    # }

    if (is.null(ybreaks)) ybreaks <- pretty(ylim)

    # --- 3. Build Plot ---
    p <- ggplot(
        plot_df,
        aes(
            x = age,
            y = Value,
            group = interaction(Z, Model),
            color = Z,
            linetype = Model
        )
    )

    # [NEW] Lapisan Paling Bawah: Titik data observasi
    if (!is.null(plot_raw) && nrow(plot_raw) > 0) {
        p <- p +
            geom_point(
                data = plot_raw,
                aes(x = .data[[raw_x]], y = .data[[raw_y]]),
                inherit.aes = FALSE,   # Wajib FALSE agar tidak mencari kolom Z & Model
                color = "grey55",
                alpha = raw_alpha,
                size = raw_size,
                shape = 16
            )
    }

    # Lapisan Atas: Garis Kurva Z-score & Label Ujung
    p <- p +
        geom_line(linewidth = 0.7, color = "white", lineend = "round") +
        geom_line(linewidth = 0.6, lineend = "round") +
        
        geom_text(
            data = label_df,
            aes(label = Z),
            hjust = -0.3,
            size = 3.5,
            fontface = "bold",
            show.legend = FALSE
        ) +
        
        scale_x_continuous(
            breaks = xbreaks, 
            limits = c(start_x, max(max_x, max(xbreaks)) + 0.8),
            # limits = c(min(xbreaks), max(xbreaks) + 0.8), 
            expand = expansion(mult = c(0, 0.02))
        ) +
        scale_y_continuous(
            limits = ylim, breaks = ybreaks, 
            expand = expansion(mult = c(0, 0.08))
        ) +
        scale_color_manual(
            values = c(
                "Z-2" = "#0072B2", "Z-1" = "#56B4E9", "Z0"  = "#999999",
                "Z1"  = "#E69F00", "Z2"  = "#D55E00"
            ),
            drop = FALSE,
            name = NULL,
            guide = "none" 
        ) +
        scale_linetype_manual(
            values = c(
                "Model Referensi WHO" = "22", 
                "Model Lokal" = "solid"
            ),
            name = NULL
        ) +
        labs(x = xlab, y = ylab) +
        coord_cartesian(clip = "off") +
        theme_minimal(base_size = 12) +
        theme(
            axis.title.y = element_text(margin = margin(r = 6)),
            legend.box = "horizontal",
            legend.position = if (show_legend) c(0.98, 0.02) else "none", 
            legend.justification = c("right", "bottom"),
            legend.background = element_blank(),
            legend.box.background = element_blank(),
            legend.key.width = unit(1.2, "cm"), 
            legend.key.height = unit(0.4, "cm"),
            legend.text = element_text(size = 10),

            panel.grid = element_blank(),
            axis.line = element_line(color = "black", linewidth = 0.5),
            axis.ticks = element_line(color = "black", linewidth = 0.5),
            axis.ticks.length = unit(0.15, "cm"),
            axis.text = element_text(size = 10, color = "black"),
            plot.margin = margin(t = 20, r = 35, b = 4, l = 24)
        )

    if (!is.null(sex_label)) {
        p <- p +
            annotation_custom(
                grid::textGrob(
                    sex_label, x = unit(-0.05, "npc"), y = unit(1.015, "npc"),      
                    just = c("left", "bottom"),
                    gp = grid::gpar(fontsize = 12, fontface = "plain")
                )
            )
    }
    
    return(p)
}