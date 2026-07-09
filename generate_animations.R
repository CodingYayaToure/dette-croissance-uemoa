#############################################################
# Dette exterieure et croissance dans l'UEMOA
# Generation des figures animees (GIF), qualite publication
# Auteur : Yaya Toure
#
# Ce script NE DEPEND PAS de gganimate (dont le moteur de rendu
# s'est revele peu fiable selon les machines/versions installees).
# Chaque frame est une image ggplot2 tout a fait classique,
# generee par une boucle for et sauvegardee avec ggsave() : c'est
# la methode la plus simple et la plus portable qui soit, elle ne
# depend que de ggplot2 lui-meme.
#
# Dependances : ggplot2, scales
# Pour l'assemblage final en GIF (2 options, l'une des deux suffit) :
#   - install.packages("gifski")            [recommande]
#   - sudo apt-get install imagemagick gifsicle   [Linux/Mac, repli]
#
# Sortie : figures/fig1_nuage_panel_anim.gif
#          figures/fig2_trajectoires_dette_anim.gif
#          figures/fig3a_residus_anim.gif
#          figures/fig3b_qqplot_anim.gif
#          figures/fig3_diagnostics_anim.gif (fusion des 2 precedents)
#
# A executer depuis le dossier contenant panel_uemoa.csv.
# Duree indicative : 1-3 minutes selon la machine.
#############################################################

library(ggplot2)

panel <- read.csv("panel_uemoa.csv")
panel$pays <- factor(panel$pays)
panel$annee_f <- factor(panel$annee)

palette_pays <- c(
  "Senegal"      = "#DF8021",
  "Benin"        = "#264653",
  "BurkinaFaso"  = "#2A9D8F",
  "CoteIvoire"   = "#457B9D",
  "GuineeBissau" = "#8AB17D",
  "Mali"         = "#E9C46A",
  "Niger"        = "#6D597A"
)

theme_uemoa <- function(base_size = 12) {
  theme_minimal(base_size = base_size, base_family = "sans") +
    theme(
      plot.title = element_text(face = "bold", size = rel(1.2), margin = margin(b = 3)),
      plot.subtitle = element_text(color = "grey35", size = rel(0.9), margin = margin(b = 10), face = "bold"),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = "grey91", linewidth = 0.35),
      axis.title = element_text(face = "bold", size = rel(0.85)),
      axis.text = element_text(color = "grey25", size = rel(0.8)),
      legend.title = element_blank(),
      legend.text = element_text(size = rel(0.78)),
      legend.key.height = unit(4, "mm"),
      plot.caption = element_text(color = "grey55", size = rel(0.65), hjust = 0, margin = margin(t = 8)),
      plot.background = element_rect(fill = "white", color = NA),
      plot.margin = margin(10, 14, 8, 8)
    )
}

dir.create("figures", showWarnings = FALSE)

# ============================================================
# Assemblage d'une serie de fichiers PNG en GIF anime.
#   1) gifski si installe (recommande)
#   2) sinon ImageMagick ('convert') puis gifsicle pour optimiser
# ============================================================
assembler_gif <- function(frames, fichier_gif, fps) {
  if (requireNamespace("gifski", quietly = TRUE)) {
    gifski::gifski(frames, fichier_gif, delay = 1 / fps, loop = TRUE)
    cat("GIF cree (gifski) :", fichier_gif, "(", round(file.size(fichier_gif) / 1024), "Ko )\n")
    return(invisible(NULL))
  }
  delai_cs <- max(1, round(100 / fps))
  ok <- tryCatch({
    system2("convert", c("-delay", delai_cs, "-loop", "0", frames, fichier_gif))
    file.exists(fichier_gif) && file.size(fichier_gif) > 0
  }, error = function(e) FALSE)
  if (!isTRUE(ok)) {
    stop(
      "Impossible de creer le GIF '", fichier_gif, "'.\n",
      "Aucune des deux methodes n'est disponible sur cette machine.\n",
      "Solution recommandee : install.packages('gifski')\n",
      "Alternative (Linux/Mac) : installer ImageMagick (commande 'convert')."
    )
  }
  if (nzchar(Sys.which("gifsicle"))) {
    fichier_tmp <- paste0(fichier_gif, ".opt.gif")
    system2("gifsicle", c("-O3", "--lossy=30", fichier_gif, "-o", fichier_tmp))
    if (file.exists(fichier_tmp) && file.size(fichier_tmp) > 0) file.rename(fichier_tmp, fichier_gif)
  }
  cat("GIF cree (ImageMagick) :", fichier_gif, "(", round(file.size(fichier_gif) / 1024), "Ko )\n")
  invisible(NULL)
}

# Dossier de travail pour les frames intermediaires (nettoye a la fin)
dossier_frames <- "frames_tmp"
dir.create(dossier_frames, showWarnings = FALSE)

# ============================================================
# ANIMATION 1 : nuage de points, revelation annee par annee,
# avec la droite de regression MCO visible en reference fixe
# ============================================================
cat("Animation 1/3 : nuage de points...\n")
annees <- sort(unique(panel$annee))
regression_complete <- lm(croissance_pib ~ dette_ext_gni, data = panel)
grille_x <- data.frame(dette_ext_gni = seq(min(panel$dette_ext_gni), max(panel$dette_ext_gni), length.out = 100))
pred <- predict(regression_complete, grille_x, se.fit = TRUE)
grille_x$fit <- pred$fit
grille_x$lwr <- pred$fit - 1.96 * pred$se.fit
grille_x$upr <- pred$fit + 1.96 * pred$se.fit

fichiers_f1 <- character(0)
for (i in seq_along(annees)) {
  a <- annees[i]
  sous <- panel[panel$annee <= a, ]
  p <- ggplot() +
    geom_ribbon(data = grille_x, aes(dette_ext_gni, ymin = lwr, ymax = upr), fill = "grey70", alpha = 0.22) +
    geom_line(data = grille_x, aes(dette_ext_gni, fit), color = "grey25", linewidth = 0.9, linetype = "42") +
    geom_point(data = sous, aes(dette_ext_gni, croissance_pib, color = pays), size = 3.2, alpha = 0.9) +
    scale_color_manual(values = palette_pays, drop = FALSE) +
    coord_cartesian(xlim = range(panel$dette_ext_gni), ylim = range(panel$croissance_pib)) +
    labs(
      title = "Croissance et dette extérieure dans l'UEMOA",
      subtitle = paste("Année :", a),
      x = "Dette extérieure (% du RNB)", y = "Croissance du PIB réel (%)",
      caption = "Source : Banque mondiale, via Our World in Data · Droite : régression MCO sur l'échantillon complet (2000-2023)"
    ) +
    theme_uemoa()
  fichier <- file.path(dossier_frames, sprintf("f1_%03d.png", i))
  ggsave(fichier, p, width = 7.5, height = 5.25, dpi = 150, bg = "white")
  fichiers_f1 <- c(fichiers_f1, fichier)
}
# Pause sur la derniere annee avant la boucle du GIF
fichiers_f1 <- c(fichiers_f1, rep(fichiers_f1[length(fichiers_f1)], 12))
assembler_gif(fichiers_f1, "figures/fig1_nuage_panel_anim.gif", fps = 8)

# ============================================================
# ANIMATION 2 : trajectoires de la dette, tracees progressivement
# ============================================================
cat("Animation 2/3 : trajectoires de la dette...\n")
fichiers_f2 <- character(0)
for (i in seq_along(annees)) {
  a <- annees[i]
  sous <- panel[panel$annee <= a, ]
  p <- ggplot(sous, aes(annee, dette_ext_gni, color = pays, group = pays)) +
    geom_line(linewidth = 1.1) +
    scale_color_manual(values = palette_pays, drop = FALSE) +
    scale_x_continuous(limits = range(panel$annee), breaks = seq(2000, 2023, 5)) +
    coord_cartesian(ylim = range(panel$dette_ext_gni)) +
    labs(
      title = "Trajectoires de la dette extérieure dans l'UEMOA",
      subtitle = paste("Année :", a),
      x = "Année", y = "Dette extérieure (% du RNB)",
      caption = "Source : Banque mondiale, International Debt Statistics, via Our World in Data"
    ) +
    theme_uemoa()
  fichier <- file.path(dossier_frames, sprintf("f2_%03d.png", i))
  ggsave(fichier, p, width = 7.5, height = 5.25, dpi = 150, bg = "white")
  fichiers_f2 <- c(fichiers_f2, fichier)
}
fichiers_f2 <- c(fichiers_f2, rep(fichiers_f2[length(fichiers_f2)], 12))
assembler_gif(fichiers_f2, "figures/fig2_trajectoires_dette_anim.gif", fps = 8)

# ============================================================
# ANIMATION 3 : diagnostics du modele, un pays mis en evidence
# tour a tour dans les deux graphiques (residus + QQ-plot)
# ============================================================
cat("Animation 3/3 : diagnostics du modele...\n")
modele_fe <- lm(croissance_pib ~ dette_ext_gni + pays, data = panel)
ajustees  <- fitted(modele_fe)
residus   <- residuals(modele_fe)

qq <- as.data.frame(qqnorm(residus, plot.it = FALSE))
qq$pays <- panel$pays
qq_line_slope <- diff(quantile(residus, c(.25, .75))) / diff(qnorm(c(.25, .75)))
qq_line_intercept <- quantile(residus, .25) - qq_line_slope * qnorm(.25)

diag_df <- data.frame(fitted = ajustees, resid = residus, pays = panel$pays)
pays_liste <- levels(panel$pays)

fichiers_f3a <- character(0)
fichiers_f3b <- character(0)
for (i in seq_along(pays_liste)) {
  p_nom <- pays_liste[i]
  en_evidence_a <- diag_df$pays == p_nom
  en_evidence_b <- qq$pays == p_nom

  pa <- ggplot(diag_df, aes(fitted, resid)) +
    geom_hline(yintercept = 0, linetype = "42", color = "grey45", linewidth = 0.7) +
    geom_point(color = ifelse(en_evidence_a, "#DF8021", "grey82"),
               size = ifelse(en_evidence_a, 3.4, 1.9),
               alpha = ifelse(en_evidence_a, 1, 0.55)) +
    labs(title = "Résidus vs valeurs ajustées", subtitle = paste("Pays mis en évidence :", p_nom),
         x = "Valeurs ajustées", y = "Résidus") +
    theme_uemoa()
  fichier_a <- file.path(dossier_frames, sprintf("f3a_%03d.png", i))
  ggsave(fichier_a, pa, width = 5.6, height = 5.2, dpi = 150, bg = "white")
  fichiers_f3a <- c(fichiers_f3a, fichier_a)

  pb <- ggplot(qq, aes(x, y)) +
    geom_abline(slope = qq_line_slope, intercept = qq_line_intercept,
                linetype = "42", color = "grey45", linewidth = 0.7) +
    geom_point(color = ifelse(en_evidence_b, "#DF8021", "grey82"),
               size = ifelse(en_evidence_b, 3.4, 1.9),
               alpha = ifelse(en_evidence_b, 1, 0.55)) +
    labs(title = "QQ-plot des résidus", subtitle = paste("Pays mis en évidence :", p_nom),
         x = "Quantiles théoriques", y = "Quantiles observés") +
    theme_uemoa()
  fichier_b <- file.path(dossier_frames, sprintf("f3b_%03d.png", i))
  ggsave(fichier_b, pb, width = 5.6, height = 5.2, dpi = 150, bg = "white")
  fichiers_f3b <- c(fichiers_f3b, fichier_b)
}
fichiers_f3a <- c(fichiers_f3a, rep(fichiers_f3a[length(fichiers_f3a)], 8))
fichiers_f3b <- c(fichiers_f3b, rep(fichiers_f3b[length(fichiers_f3b)], 8))
assembler_gif(fichiers_f3a, "figures/fig3a_residus_anim.gif", fps = 5)
assembler_gif(fichiers_f3b, "figures/fig3b_qqplot_anim.gif", fps = 5)

# Fusion cote a cote des deux animations de diagnostic (meme nombre
# de frames pour les deux, donc simple a assembler paire par paire)
cat("Fusion des 2 animations de diagnostic...\n")
combinaison_ok <- tryCatch({
  if (!requireNamespace("magick", quietly = TRUE)) stop("package 'magick' non installe")
  fichiers_combo <- character(0)
  for (i in seq_along(fichiers_f3a)) {
    im_a <- magick::image_read(fichiers_f3a[i])
    im_b <- magick::image_read(fichiers_f3b[i])
    combo <- magick::image_append(c(im_a, im_b))
    fichier_c <- file.path(dossier_frames, sprintf("f3combo_%03d.png", i))
    magick::image_write(combo, fichier_c)
    fichiers_combo <- c(fichiers_combo, fichier_c)
    rm(im_a, im_b, combo)
  }
  assembler_gif(fichiers_combo, "figures/fig3_diagnostics_anim.gif", fps = 5)
  TRUE
}, error = function(e) {
  message("Fusion impossible (", conditionMessage(e), "). ",
          "fig3a_residus_anim.gif et fig3b_qqplot_anim.gif restent disponibles separement.")
  FALSE
})

unlink(dossier_frames, recursive = TRUE)
cat("\nToutes les animations sont generees dans figures/\n")
