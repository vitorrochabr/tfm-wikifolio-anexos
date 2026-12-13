# Representacion determinista del modelo guardado; no se ajusta ninguna mixtura.
# Ejecutar desde analisis/principal. Argumento opcional: carpeta de salida.
Sys.setlocale("LC_CTYPE", "English_United States.utf8")
source("00_configuracion.R", encoding = "UTF-8")
suppressPackageStartupMessages({library(mclust); library(ggplot2); library(data.table)})
args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args)) args[1] else "../../figuras/salidas"
dir.create(out, recursive = TRUE, showWarnings = FALSE)
archivo <- "resultados/04_lpa_exploracion/20261029_103248083487/lpa_exploracion.rds"
antes <- tools::md5sum(archivo)
original <- readRDS(archivo)$modelo
m <- original
G <- m$G
stopifnot(G == 9L, m$modelName == "VVV", ncol(m$z) == G + 1L)
# Misma parte gaussiana del script 10, sin cambiar sus parametros estimados.
ok <- m$classification > 0
m$data <- m$data[ok, , drop = FALSE]
m$n <- sum(ok)
m$z <- m$z[ok, seq_len(G), drop = FALSE]
m$z <- m$z / rowSums(m$z)
m$classification <- m$classification[ok]
m$parameters$pro <- m$parameters$pro[seq_len(G)]
m$parameters$pro <- m$parameters$pro / sum(m$parameters$pro)
m$parameters$Vinv <- NULL
m$hypvol <- NA_real_
# MclustDR usa algebra de los parametros ya guardados (SVD y autovectores),
# no llama a Mclust, EM, lm, glm, gam ni bootstrap.
dr <- MclustDR(m)
proporcion <- 100 * dr$evalues / sum(dr$evalues)
stopifnot(abs(sum(proporcion[1:2]) - 91.62) < .02)
datos <- data.table(d1 = dr$dir[, 1], d2 = dr$dir[, 2], perfil = m$classification)
grupo <- c("Alto", "Intermedio", "Alto", "Bajo", "Intermedio", "Intermedio", "Intermedio", "Intermedio", "Bajo")
datos[, riesgo := factor(grupo[perfil], levels = c("Bajo", "Intermedio", "Alto"))]
# Centros del modelo como filas suplementarias, no nuevas medias estimadas.
centros <- t(scale(t(m$parameters$mean), center = colMeans(m$data), scale = FALSE) %*% dr$basis[, 1:2])
centros <- data.table(perfil = 1:G, d1 = centros[1, ], d2 = centros[2, ])
centros[, riesgo := factor(grupo[perfil], levels = levels(datos$riesgo))]
etiquetas <- copy(centros)
etiquetas[perfil == 2, `:=`(d1 = -.1, d2 = .85)]
etiquetas[perfil == 5, `:=`(d1 = 1.05, d2 = .55)]
guias <- merge(centros[perfil %in% c(2, 5)], etiquetas[, .(perfil, xfin = d1, yfin = d2)], by = "perfil")
dec <- scales::label_number(decimal.mark = ",", big.mark = ".")
pal <- c(Bajo = "#0072B2", Intermedio = "#009E73", Alto = "#D55E00")
g <- ggplot(datos, aes(d1, d2)) +
  geom_point(aes(colour = riesgo), alpha = .09, size = .6) +
  geom_point(data = centros, aes(fill = riesgo), shape = 21, size = 6,
             colour = "white", stroke = .6) +
  geom_segment(data = guias, aes(xend = xfin, yend = yfin),
               colour = "#777777", linewidth = .3) +
  geom_label(data = etiquetas, aes(label = perfil, fill = riesgo),
             size = 3.7, colour = "black", label.padding = unit(.1, "lines"),
             show.legend = FALSE) +
  scale_colour_manual(values = pal, name = "Grupo de riesgo") +
  scale_fill_manual(values = pal, name = "Grupo de riesgo") +
  scale_x_continuous(labels = dec, expand = expansion(mult = .08)) +
  scale_y_continuous(labels = dec, expand = expansion(mult = .08)) +
  labs(x = sprintf("Dirección 1 (%s %%)", sub("\\.", ",", sprintf("%.2f", proporcion[1]))),
       y = sprintf("Dirección 2 (%s %%)", sub("\\.", ",", sprintf("%.2f", proporcion[2])))) +
  theme_minimal(base_size = 11, base_family = "Arial") +
  theme(axis.text = element_text(size = 10, colour = "#333333"),
        panel.grid.major = element_line(colour = "#E3E6E8", linewidth = .3),
        panel.grid.minor = element_blank(), legend.position = "bottom",
        plot.margin = margin(10, 12, 10, 10))
ggsave(file.path(out, "01_MclustDR_G9.pdf"), g, width = 16, height = 12, units = "cm", device = cairo_pdf)
stopifnot(identical(antes, tools::md5sum(archivo)))
writeLines(c("Proyeccion determinista de parametros guardados; ningun ajuste estadistico.",
             paste("Separacion en el plano:", sum(proporcion[1:2])),
             paste("Modelo original MD5:", unname(antes))),
           file.path(out, "VERIFICACION_MCLUSTDR.txt"))
