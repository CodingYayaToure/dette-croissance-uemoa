#############################################################
# Dette exterieure et croissance dans l'UEMOA
# Generation des figures animees (GIF), qualite publication
# Auteur : Yaya Toure
#
# Dependances : ggplot2, gganimate, scales
# Pour le meilleur rendu (fichiers plus legers, plus rapide) :
#   install.packages("gifski")
# Sinon, ce script se rabat automatiquement sur ImageMagick
# ('convert') puis gifsicle pour l'optimisation finale :
#   sudo apt-get install imagemagick gifsicle
#
# Sortie : figures/fig1_nuage_panel_anim.gif
#          figures/fig2_trajectoires_dette_anim.gif
#          figures/fig3_diagnostics_anim.gif (+ fig3a/fig3b separement)
#
# A executer depuis le dossier contenant panel_uemoa.csv.
# Duree indicative : 2-5 minutes selon la machine.
#############################################################

library(ggplot2)
library(gganimate)
library(scales)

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

dir.create("figures_pro", showWarnings = FALSE)

# ============================================================
# Assemblage GIF, avec repli en cas d'echec :
#   1) gifski (recommande : install.packages("gifski"), aucune
#      dependance systeme, fonctionne pareil sur Windows/Mac/Linux)
#   2) rendu manuel image par image (file_renderer) puis assemblage
#      en ligne de commande (ImageMagick 'convert', puis gifsicle
#      pour l'optimisation) - plus lent mais tres fiable, ne
#      necessite que ImageMagick soit installe sur la machine
# ============================================================
assembler_gif <- function(anim_gg, fichier_gif, nframes, fps, width, height, res, end_pause = 0) {

  # Strategies 1 et 2 (renderers gganimate natifs) : nframes = nombre
  # de frames d'animation, end_pause = frames de pause supplementaires
  # a la fin (geres nativement par gganimate, pas de double comptage).

  # --- Strategie 1 : gifski (la plus fiable, recommandee) ---
  if (requireNamespace("gifski", quietly = TRUE)) {
    gganimate::animate(
      anim_gg, nframes = nframes, fps = fps, width = width, height = height, res = res,
      end_pause = end_pause,
      renderer = gganimate::gifski_renderer(fichier_gif, loop = TRUE)
    )
    if (file.exists(fichier_gif) && file.size(fichier_gif) > 0) {
      cat("GIF cree (gifski) :", fichier_gif, "(", round(file.size(fichier_gif) / 1024), "Ko )\n")
      return(invisible(NULL))
    }
    message("gifski installe mais echec du rendu, tentative avec magick...")
  }

  # --- Strategie 2 : rendu manuel image par image, puis assemblage ---
  message("gifski non installe : rendu manuel (plus lent, mais fiable).")
  dossier <- normalizePath(tempfile("frames_"), mustWork = FALSE)
  dir.create(dossier, recursive = TRUE)
  gganimate::animate(
    anim_gg, nframes = nframes, fps = fps, width = width, height = height, res = res,
    renderer = gganimate::file_renderer(dir = dossier, prefix = "frame", overwrite = TRUE)
  )
  frames <- sort(list.files(dossier, pattern = "\\.png$", full.names = TRUE))

  # Diagnostic explicite si aucune frame n'a ete produite, plutot que
  # de laisser ImageMagick echouer avec un message peu comprehensible.
  if (length(frames) == 0) {
    stop(
      "Aucune image n'a ete produite par gganimate::animate() dans '", dossier, "'.\n",
      "Contenu du dossier : ", paste(list.files(dossier), collapse = ", "), "\n",
      "Causes possibles : version de gganimate/ggplot2, permissions d'ecriture, ",
      "ou erreur silencieuse lors du rendu d'une frame.\n",
      "Solution recommandee : install.packages('gifski') puis relancer ce script ",
      "(la strategie 1 ci-dessus est alors utilisee automatiquement et evite ce probleme)."
    )
  }

  if (end_pause > 0) {
    derniere <- frames[length(frames)]
    for (k in seq_len(end_pause)) {
      cible <- file.path(dossier, sprintf("zzpause_%03d.png", k))
      file.copy(derniere, cible)
    }
    frames <- sort(list.files(dossier, pattern = "\\.png$", full.names = TRUE))
  }
  delai_cs <- max(1, round(100 / fps))
  system2("convert", c("-delay", delai_cs, "-loop", "0", frames, fichier_gif))
  if (nzchar(Sys.which("gifsicle"))) {
    fichier_tmp <- paste0(fichier_gif, ".opt.gif")
    system2("gifsicle", c("-O3", "--lossy=30", fichier_gif, "-o", fichier_tmp))
    if (file.exists(fichier_tmp) && file.size(fichier_tmp) > 0) file.rename(fichier_tmp, fichier_gif)
  }
  cat("GIF cree (rendu manuel) :", fichier_gif, "(", round(file.size(fichier_gif) / 1024), "Ko )\n")
  unlink(dossier, recursive = TRUE)
  invisible(NULL)
}

# ============================================================
# ANIMATION 1 : nuage de points, revelation annee par annee,
# avec la droite de regression MCO visible en reference fixe
# ============================================================
anim1 <- ggplot(panel, aes(dette_ext_gni, croissance_pib)) +
  geom_smooth(method = "lm", se = TRUE, color = "grey25", fill = "grey70",
              alpha = 0.22, linewidth = 0.9, linetype = "42") +
  geom_point(aes(color = pays), size = 3.4, alpha = 0.9) +
  scale_color_manual(values = palette_pays) +
  labs(
    title = "Croissance et dette extérieure dans l'UEMOA",
    subtitle = "Année : {round(frame_time)}",
    x = "Dette extérieure (% du RNB)", y = "Croissance du PIB réel (%)",
    caption = "Source : Banque mondiale, via Our World in Data · Droite : régression MCO sur l'échantillon complet (2000-2023)"
  ) +
  theme_uemoa() +
  transition_time(annee) +
  shadow_mark(past = TRUE, future = FALSE, alpha = 1) +
  enter_fade() + enter_grow() +
  ease_aes("cubic-in-out")

assembler_gif(anim1, "figures_pro/fig1_nuage_panel_anim.gif",
              nframes = 100, fps = 20, width = 1500, height = 1050, res = 200, end_pause = 25)

# ============================================================
# ANIMATION 2 : trajectoires de la dette, tracees progressivement
# ============================================================
anim2 <- ggplot(panel, aes(annee, dette_ext_gni, color = pays, group = pays)) +
  geom_line(linewidth = 1.15) +
  geom_point(size = 2.2) +
  scale_color_manual(values = palette_pays) +
  scale_x_continuous(breaks = seq(2000, 2023, 5)) +
  labs(
    title = "Trajectoires de la dette extérieure dans l'UEMOA",
    subtitle = "Année : {round(frame_along)}",
    x = "Année", y = "Dette extérieure (% du RNB)",
    caption = "Source : Banque mondiale, International Debt Statistics, via Our World in Data"
  ) +
  theme_uemoa() +
  transition_reveal(annee) +
  ease_aes("cubic-in-out")

assembler_gif(anim2, "figures_pro/fig2_trajectoires_dette_anim.gif",
              nframes = 100, fps = 20, width = 1500, height = 1020, res = 200, end_pause = 25)

# ============================================================
# ANIMATION 3 : diagnostics du modele, un pays mis en evidence
# tour a tour dans les deux graphiques (residus + QQ-plot)
# ============================================================
modele_fe <- lm(croissance_pib ~ dette_ext_gni + pays, data = panel)
ajustees  <- fitted(modele_fe)
residus   <- residuals(modele_fe)

qqd <- as.data.frame(qqnorm(residus, plot.it = FALSE))
qqd <- qqd[order(residus), ]
qqd$pays <- panel$pays[order(residus)]
qq_line_slope <- diff(quantile(residus, c(.25, .75))) / diff(qnorm(c(.25, .75)))
qq_line_intercept <- quantile(residus, .25) - qq_line_slope * qnorm(.25)

diag_df <- data.frame(fitted = ajustees, resid = residus, pays = panel$pays)

pays_liste <- levels(panel$pays)
construire_frames_highlight <- function(df, group_col) {
  do.call(rbind, lapply(pays_liste, function(p) {
    d <- df
    d$etat <- p
    d$en_evidence <- df[[group_col]] == p
    d
  }))
}
diag_frames <- construire_frames_highlight(diag_df, "pays")
diag_frames$etat <- factor(diag_frames$etat, levels = pays_liste)

qq_frames <- construire_frames_highlight(qqd, "pays")
qq_frames$etat <- factor(qq_frames$etat, levels = pays_liste)

anim3a <- ggplot(diag_frames, aes(fitted, resid)) +
  geom_hline(yintercept = 0, linetype = "42", color = "grey45", linewidth = 0.7) +
  geom_point(aes(color = en_evidence, size = en_evidence, alpha = en_evidence)) +
  scale_color_manual(values = c(`TRUE` = "#DF8021", `FALSE` = "grey82"), guide = "none") +
  scale_size_manual(values = c(`TRUE` = 3.6, `FALSE` = 2), guide = "none") +
  scale_alpha_manual(values = c(`TRUE` = 1, `FALSE` = 0.55), guide = "none") +
  labs(title = "Résidus vs valeurs ajustées", subtitle = "Pays mis en évidence : {closest_state}",
       x = "Valeurs ajustées", y = "Résidus") +
  theme_uemoa() +
  transition_states(etat, transition_length = 2, state_length = 2) +
  ease_aes("cubic-in-out")

anim3b <- ggplot(qq_frames, aes(x, y)) +
  geom_abline(slope = qq_line_slope, intercept = qq_line_intercept,
              linetype = "42", color = "grey45", linewidth = 0.7) +
  geom_point(aes(color = en_evidence, size = en_evidence, alpha = en_evidence)) +
  scale_color_manual(values = c(`TRUE` = "#DF8021", `FALSE` = "grey82"), guide = "none") +
  scale_size_manual(values = c(`TRUE` = 3.6, `FALSE` = 2), guide = "none") +
  scale_alpha_manual(values = c(`TRUE` = 1, `FALSE` = 0.55), guide = "none") +
  labs(title = "QQ-plot des résidus", subtitle = "Pays mis en évidence : {closest_state}",
       x = "Quantiles théoriques", y = "Quantiles observés") +
  theme_uemoa() +
  transition_states(etat, transition_length = 2, state_length = 2) +
  ease_aes("cubic-in-out")

# On genere d'abord les deux animations completes et autonomes
# (deja utilisables telles quelles), puis on tente de les combiner
# cote a cote en une seule image. Si la combinaison echoue (memoire
# limitee, etc.), les deux GIF separes restent le resultat final :
# rien n'est perdu.
assembler_gif(anim3a, "figures_pro/fig3a_residus_anim.gif",
              nframes = 90, fps = 10, width = 1300, height = 1000, res = 190, end_pause = 15)
assembler_gif(anim3b, "figures_pro/fig3b_qqplot_anim.gif",
              nframes = 90, fps = 10, width = 1300, height = 1000, res = 190, end_pause = 15)

combinaison_ok <- FALSE
if (requireNamespace("magick", quietly = TRUE)) {
  combinaison_ok <- tryCatch({
    g1 <- magick::image_read("figures_pro/fig3a_residus_anim.gif")
    g2 <- magick::image_read("figures_pro/fig3b_qqplot_anim.gif")
    n <- min(length(g1), length(g2))
    dossier_combo <- normalizePath(tempfile("frames_combo_"), mustWork = FALSE)
    dir.create(dossier_combo, recursive = TRUE)
    for (i in seq_len(n)) {
      combo_i <- magick::image_append(c(g1[i], g2[i]))
      magick::image_write(combo_i, file.path(dossier_combo, sprintf("combo_%04d.png", i)))
      rm(combo_i)
      if (i %% 10 == 0) gc(full = TRUE)
    }
    frames_combo <- sort(list.files(dossier_combo, full.names = TRUE))
    system2("convert", c("-delay", "10", "-loop", "0", frames_combo, "figures_pro/fig3_diagnostics_anim.gif"))
    if (nzchar(Sys.which("gifsicle"))) {
      system2("gifsicle", c("-O3", "--lossy=30", "figures_pro/fig3_diagnostics_anim.gif",
                             "-o", "figures_pro/fig3_diagnostics_anim_opt.gif"))
      if (file.exists("figures_pro/fig3_diagnostics_anim_opt.gif") &&
          file.size("figures_pro/fig3_diagnostics_anim_opt.gif") > 0) {
        file.rename("figures_pro/fig3_diagnostics_anim_opt.gif", "figures_pro/fig3_diagnostics_anim.gif")
      }
    }
    unlink(dossier_combo, recursive = TRUE)
    file.exists("figures_pro/fig3_diagnostics_anim.gif") && file.size("figures_pro/fig3_diagnostics_anim.gif") > 0
  }, error = function(e) {
    message("Combinaison des 2 GIF de diagnostic impossible (", conditionMessage(e), ").\n",
            "Ce n'est pas bloquant : fig3a_residus_anim.gif et fig3b_qqplot_anim.gif ",
            "restent disponibles separement et sont deja complets.")
    FALSE
  })
}

if (isTRUE(combinaison_ok)) {
  cat("GIF cree (combine) : figures_pro/fig3_diagnostics_anim.gif (",
      round(file.size("figures_pro/fig3_diagnostics_anim.gif") / 1024), "Ko )\n")
} else {
  cat("Pas de version combinee : utiliser fig3a_residus_anim.gif et fig3b_qqplot_anim.gif separement.\n")
}

cat("Toutes les animations sont generees dans figures_pro/\n")
