# =============================================================
# RUBBERSIGNAL TECHNOLOGIES — Note mensuelle « Caoutchouc africain : prix et risques EUDR »
# Version : 1.0 (29/11/2026). Maquette validée par l'évaluateur le 29/11/2026.
# Principe : la note relit les MÊMES données publiques que le site
#   (site/data/terminal.json, site/data/eudr_bassins.js, data/reference/prix_apromac.csv) :
#   séries sous licence libre seulement, déjà contrôlées par la garde licence.
# Textes d'analyse : data/reference/note_mensuelle.csv (rédigés, puis relus par
#   l'évaluateur). Tant qu'un texte est au statut « projet », la note porte le
#   bandeau « PROJET » et ne doit pas être diffusée.
# Sorties : site/notes/n<numero>/fr.html et en.html (page web non indexée),
#           output/notes/RubberSignal_note_n<numero>_<langue>.pdf (si --pdf, Chrome ou Edge),
#           output/notes/RubberSignal_note_n<numero>_donnees.xlsx (si openxlsx est installé).
# Usage   : Rscript scripts/10_note_mensuelle.R 0 [--pdf]
# =============================================================

NM_VERSION <- "Note mensuelle v1"
MOIS_FR <- c("janvier", "février", "mars", "avril", "mai", "juin", "juillet", "août", "septembre", "octobre", "novembre", "décembre")
MOIS_EN <- c("January", "February", "March", "April", "May", "June", "July", "August", "September", "October", "November", "December")

# ---- Formats -------------------------------------------------------------
nm_mois <- function(p, langue) {             # "2026-09" -> "septembre 2026" / "September 2026"
  m <- as.integer(substr(p, 6, 7)); a <- substr(p, 1, 4)
  paste((if (langue == "fr") MOIS_FR else MOIS_EN)[m], a)
}
nm_mois_court <- function(p, langue) {
  m <- as.integer(substr(p, 6, 7))
  ab <- if (langue == "fr") c("janv.", "févr.", "mars", "avr.", "mai", "juin", "juil.", "août", "sept.", "oct.", "nov.", "déc.")
        else c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")
  paste(ab[m], substr(p, 3, 4))
}
nm_num <- function(x, d = 0, langue = "fr") {
  if (length(x) == 0 || is.na(x)) return("–")
  s <- formatC(round(x, d), format = "f", digits = d, big.mark = if (langue == "fr") "\u202f" else ",")
  if (langue == "fr") s <- chartr(".", ",", s)
  sub("^-", "\u2212", s)
}
nm_pct <- function(x, d = 1, langue = "fr", signe = FALSE)
  paste0(if (signe && isTRUE(round(x, d) > 0)) "+" else "", nm_num(x, d, langue), if (langue == "fr") "\u00a0%" else "%")
nm_apos <- function(s) gsub("'", "\u2019", s, fixed = TRUE)
nm_esc <- function(s) { s <- gsub("&", "&amp;", s, fixed = TRUE); s <- gsub("<", "&lt;", s, fixed = TRUE); gsub(">", "&gt;", s, fixed = TRUE) }

# ---- Données --------------------------------------------------------------
nm_charger <- function(racine = ".") {
  f <- function(...) file.path(racine, ...)
  t <- jsonlite::fromJSON(f("site/data/terminal.json"), simplifyVector = FALSE)
  e_txt <- paste(readLines(f("site/data/eudr_bassins.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  e <- jsonlite::fromJSON(sub(";[[:space:]]*$", "", sub("^window.RS_EUDR = ", "", e_txt)), simplifyVector = FALSE)
  ap <- utils::read.csv(f("data/reference/prix_apromac.csv"), stringsAsFactors = FALSE, encoding = "UTF-8")
  tx <- utils::read.csv(f("data/reference/note_mensuelle.csv"), stringsAsFactors = FALSE, encoding = "UTF-8")
  ve <- utils::read.csv(f("data/reference/eudr_veille.csv"), stringsAsFactors = FALSE, encoding = "UTF-8")
  list(t = t, e = e, ap = ap, tx = tx, ve = ve, racine = racine)
}

# Valeurs qui remplacent les {repères} des textes
nm_valeurs <- function(d, langue) {
  r <- d$t$rapi$mois; n <- length(r)
  der <- r[[n]]; dern12 <- r[max(1, n - 11):n]
  dec <- vapply(dern12, function(m) m$decote, numeric(1))
  vol12 <- sum(vapply(dern12, function(m) m$vol_t, numeric(1)))
  val12 <- sum(vapply(dern12, function(m) m$vol_t * 1000 * m$ci_eur, numeric(1)))
  o <- d$t$afrique$origines
  vt <- vapply(o, function(x) x$vol_tsnr_t, numeric(1))
  ci <- vt[vapply(o, function(x) x$code == "CI", logical(1))]
  hb <- Filter(function(b) b$id == "harbel", d$e$bassins)[[1]]
  ap <- d$ap[order(d$ap$mois), ]; apd <- ap[nrow(ap), ]
  point <- val12 / 100
  # Phrase « autres origines » calculée ici, au format de la langue
  autres <- Filter(function(x) !isTRUE(x$reference), o)
  ec <- vapply(autres, function(x) x$mois[[length(x$mois)]]$ecart, numeric(1))
  nm <- vapply(autres, function(x) nm_apos(if (langue == "fr") x$nom_fr else x$nom_en), "")
  fin <- nm_mois(d$t$afrique$fin, langue)
  phrase_afr <- if (langue == "fr")
    sprintf("En %s, parmi les autres origines africaines, l’écart avec la Côte d’Ivoire va de %s (%s) à %s (%s).", fin,
            nm_pct(min(ec), 1, langue, TRUE), nm[which.min(ec)], nm_pct(max(ec), 1, langue, TRUE), nm[which.max(ec)])
  else sprintf("In %s, among the other African origins, the gap to Côte d’Ivoire ranges from %s (%s) to %s (%s).", fin,
               nm_pct(min(ec), 1, langue, TRUE), nm[which.min(ec)], nm_pct(max(ec), 1, langue, TRUE), nm[which.max(ec)])
  list(mois_dernier = nm_mois(der$p, langue),
       ci_eur = nm_num(der$ci_eur, 2, langue), asie_eur = nm_num(der$asie_eur, 2, langue),
       decote_abs = nm_pct(abs(der$decote), 1, langue), decote = nm_pct(der$decote, 1, langue),
       decote_min = nm_pct(min(dec), 1, langue), decote_max = nm_pct(max(dec), 1, langue),
       decote_moy12 = nm_pct(mean(dec), 1, langue),
       valeur_point = if (langue == "fr") paste0(nm_num(point / 1e6, 1, langue), "\u00a0M€") else paste0("€", nm_num(point / 1e6, 1, langue), "M"),
       vol_12m = nm_num(vol12, 0, langue), valeur_12m = val12,
       part_ci_afrique = nm_pct(100 * ci / sum(vt), 0, langue),
       phrase_afrique = phrase_afr,
       harbel_pct = nm_pct(hb$part_perte_foret_pct, 1, langue),
       apromac_mois = nm_mois(apd$mois, langue), apromac_prix = nm_num(apd$prix_fcfa_kg, 0, langue),
       periode_12 = paste(nm_mois(dern12[[1]]$p, langue), "–", nm_mois(der$p, langue)))
}

nm_texte <- function(d, numero, langue, bloc, v) {
  x <- d$tx[d$tx$numero == numero & d$tx$langue == langue & d$tx$bloc == bloc, ]
  if (nrow(x) != 1) stop("texte manquant : n°", numero, " ", langue, " ", bloc)
  s <- x$texte
  for (k in names(v)) s <- gsub(paste0("{", k, "}"), as.character(v[[k]]), s, fixed = TRUE)
  if (grepl("\\{[a-z_0-9]+\\}", s)) stop("repère non remplacé dans ", bloc, " : ", s)
  s
}
nm_statut_valide <- function(d, numero) all(d$tx$statut[d$tx$numero == numero] == "valide") && all(d$ve$statut == "valide")

# Rubrique « EUDR ce mois-ci » : échéances à venir, puis consignes et classement, chacun sourcé
nm_veille <- function(d, langue, date_note) {
  fr <- langue == "fr"; v <- d$ve; v$d <- as.Date(v$date)
  ech <- v[v$type == "echeance" & v$d >= as.Date(date_note), ]; ech <- ech[order(ech$d), ]
  aut <- v[v$type != "echeance", ]; aut <- aut[order(aut$d, decreasing = TRUE), ]
  ligne <- function(x) sprintf('<li><b>%s</b> · %s <span class="src">(%s)</span></li>',
    format(x$d, if (fr) "%d/%m/%Y" else "%d %b %Y"), nm_esc(if (fr) x$texte_fr else x$texte_en), nm_esc(x$source))
  paste0(
    sprintf('<h3>%s</h3><ul class="veille">%s</ul>', if (fr) "Échéances" else "Deadlines",
            paste(vapply(seq_len(nrow(ech)), function(i) ligne(ech[i, ]), ""), collapse = "")),
    sprintf('<h3>%s</h3><ul class="veille">%s</ul>', if (fr) "Consignes et classement des pays" else "Guidance and country benchmarking",
            paste(vapply(seq_len(nrow(aut)), function(i) ligne(aut[i, ]), ""), collapse = "")))
}

# ---- Graphiques SVG (aucune ressource externe) ---------------------------
nm_svg_lignes <- function(x_lab, series, couleurs, noms, langue, larg = 700, haut = 250, unite = "€/kg") {
  ml <- 52; mr <- 16; mt <- 16; mb <- 34
  n <- length(x_lab); vals <- unlist(series)
  ymin <- floor(min(vals, na.rm = TRUE) * 10) / 10; ymax <- ceiling(max(vals, na.rm = TRUE) * 10) / 10
  X <- function(i) ml + (i - 1) / max(1, n - 1) * (larg - ml - mr)
  Y <- function(v) mt + (ymax - v) / (ymax - ymin) * (haut - mt - mb)
  g <- character(0)
  for (yt in pretty(c(ymin, ymax), 5)) if (yt >= ymin && yt <= ymax)
    g <- c(g, sprintf('<line x1="%d" x2="%d" y1="%.1f" y2="%.1f" stroke="#E3DED0"/><text x="%d" y="%.1f" text-anchor="end" font-size="11" fill="#5B6660">%s</text>',
                      ml, larg - mr, Y(yt), Y(yt), ml - 6, Y(yt) + 4, nm_num(yt, 1, langue)))
  for (i in seq_len(n)) if ((n - i) %% 3 == 0)
    g <- c(g, sprintf('<text x="%.1f" y="%d" text-anchor="%s" font-size="11" fill="#5B6660">%s</text>', X(i), haut - 12,
                      if (i == n) "end" else "middle", x_lab[i]))
  for (k in seq_along(series)) {
    pts <- paste(sprintf("%.1f,%.1f", X(seq_len(n)), Y(series[[k]])), collapse = " ")
    g <- c(g, sprintf('<polyline fill="none" stroke="%s" stroke-width="2.5" points="%s"/>', couleurs[k], pts),
           sprintf('<circle cx="%.1f" cy="%.1f" r="3.5" fill="%s"/>', X(n), Y(series[[k]][n]), couleurs[k]))
  }
  leg <- paste(sprintf('<span class="leg"><i style="background:%s"></i>%s</span>', couleurs, noms), collapse = "")
  sprintf('<svg viewBox="0 0 %d %d" width="100%%" role="img" aria-label="%s">%s</svg><p class="legende">%s · %s</p>',
          larg, haut, nm_esc(paste(noms, collapse = ", ")), paste(g, collapse = ""), leg, unite)
}
nm_svg_barres <- function(x_lab, v, langue, larg = 700, haut = 190, couleur = "#2F6F8F", fort = "#9A4F12", suffixe = "", dec = 1) {
  ml <- 52; mr <- 16; mt <- 22; mb <- 46
  n <- length(v); lo <- min(0, v, na.rm = TRUE); hi <- max(0, v, na.rm = TRUE)
  Y <- function(z) mt + (hi - z) / (hi - lo) * (haut - mt - mb)
  w <- (larg - ml - mr) / n
  g <- sprintf('<line x1="%d" x2="%d" y1="%.1f" y2="%.1f" stroke="#14261F"/>', ml, larg - mr, Y(0), Y(0))
  for (i in seq_len(n)) {
    x0 <- ml + (i - 1) * w + w * 0.18
    if (is.na(v[i])) {                          # mois sans donnée : emplacement vide, marqué « n.d. »
      g <- c(g, sprintf('<text x="%.1f" y="%.1f" text-anchor="middle" font-size="10" fill="#9AA39E">%s</text>', x0 + w * 0.32, Y(0) - 4,
                        if (langue == "fr") "n.d." else "n/a"))
      next
    }
    y0 <- min(Y(0), Y(v[i])); h <- abs(Y(v[i]) - Y(0))
    col <- if (i == n) fort else couleur
    g <- c(g, sprintf('<rect x="%.1f" y="%.1f" width="%.1f" height="%.1f" fill="%s"/>', x0, y0, w * 0.64, max(h, 1), col))
    if ((n - i) %% 3 == 0 || i == n) {
      g <- c(g, sprintf('<text x="%.1f" y="%d" text-anchor="middle" font-size="11" fill="#5B6660">%s</text>', x0 + w * 0.32, haut - 10, x_lab[i]))
      ty <- if (v[i] < 0) Y(v[i]) + 13 else Y(v[i]) - 4
      g <- c(g, sprintf('<text x="%.1f" y="%.1f" text-anchor="middle" font-size="10.5" font-weight="600" fill="%s">%s</text>',
                        x0 + w * 0.32, ty, col, paste0(nm_num(v[i], dec, langue), suffixe)))
    }
  }
  sprintf('<svg viewBox="0 0 %d %d" width="100%%" role="img">%s</svg>', larg, haut, paste(g, collapse = ""))
}

nm_image_base64 <- function(chemin) {
  if (!file.exists(chemin)) return(NULL)
  paste0("data:image/jpeg;base64,", gsub("[\r\n]", "", jsonlite::base64_enc(readBin(chemin, "raw", file.info(chemin)$size))))
}

# ---- Pages ----------------------------------------------------------------
nm_html <- function(d, numero = 0, langue = "fr", date_note = Sys.Date()) {
  fr <- langue == "fr"; t <- function(a, b) if (fr) a else b
  v <- nm_valeurs(d, langue); tx <- function(b) nm_esc(nm_texte(d, numero, langue, b, v))
  valide <- nm_statut_valide(d, numero)
  r <- d$t$rapi$mois; n <- length(r); dern <- r[max(1, n - 23):n]
  labs <- vapply(dern, function(m) nm_mois_court(m$p, langue), "")
  bandeau <- if (!valide) sprintf('<div class="projet">%s</div>',
    t("PROJET — en attente de relecture par l’évaluateur : ne pas diffuser", "DRAFT — awaiting the assessor’s review: do not circulate")) else ""
  entete <- function(titre, p) sprintf('<header class="tete"><span>RubberSignal Technologies · %s n°\u00a0%d</span><span>%s</span></header>%s<h2>%s</h2>',
    t("Note mensuelle", "Monthly note"), numero, p, bandeau, titre)
  pied <- sprintf('<footer class="pied"><span>%s</span><span>contact@rubbersignal.com · rubbersignal.com</span></footer>',
    t("Information de marché, ni conseil d’investissement ni certification EUDR.", "Market information, neither investment advice nor EUDR certification."))
  der <- r[[n]]

  # Page 1 : l'essentiel
  hb <- Filter(function(b) b$id == "harbel", d$e$bassins)[[1]]
  p1 <- paste0('<section class="page">', entete(t("L’essentiel", "Key points"), "1/6"),
    sprintf('<p class="sur">%s</p>', t("Caoutchouc africain : prix et risques EUDR", "African rubber: prices and EUDR risks")),
    '<div class="chiffres">',
    sprintf('<div><b>%s</b><span>%s</span></div>', v$decote, t(paste("écart Côte d’Ivoire / Asie,", v$mois_dernier), paste("Côte d’Ivoire / Asia gap,", v$mois_dernier))),
    sprintf('<div><b>%s</b><span>%s</span></div>', if (fr) paste0(v$ci_eur, "\u00a0€/kg") else paste0("€", v$ci_eur, "/kg"),
            t("prix du caoutchouc ivoirien rendu UE", "EU-delivered price of Ivorian rubber")),
    sprintf('<div><b>%s</b><span>%s</span></div>', nm_pct(hb$part_perte_foret_pct, 1, langue),
            t("forêt 2020 perdue depuis, zone de Harbel (la plus exposée)", "2020 forest lost since, Harbel area (most exposed)")),
    '</div>',
    sprintf('<h3>%s</h3><ul class="synthese">%s</ul>', t("Ce qu’il faut retenir", "What to remember"),
            paste(sprintf("<li>%s</li>", vapply(paste0("synthese_", 1:5), tx, "")), collapse = "")),
    sprintf('<p class="signature">%s %s · %s · %s</p>', t("Note du", "Note of"), format(as.Date(date_note), if (fr) "%d/%m/%Y" else "%d %b %Y"),
            t("Évaluateur : Martial Sahiri", "Assessor: Martial Sahiri"),
            t("Méthodes : RAPI-CI v1, RAPI-Afrique v1, EUDR bassins v1.1, RSCI v2.1", "Methods: RAPI-CI v1, RAPI-Afrique v1, EUDR basins v1.1, RSCI v2.1")),
    pied, '</section>')

  # Page 2 : le prix
  ci <- vapply(dern, function(m) m$ci_eur, numeric(1)); as <- vapply(dern, function(m) m$asie_eur, numeric(1))
  dec <- vapply(dern, function(m) m$decote, numeric(1))
  p2 <- paste0('<section class="page">', entete(t("Le prix : la Côte d’Ivoire face à l’Asie (RAPI-CI)", "Price: Côte d’Ivoire against Asia (RAPI-CI)"), "2/6"),
    sprintf('<h3>%s</h3>', t("Prix d’entrée dans l’UE, caoutchouc technique (NC 4001 22 00)", "EU entry price, technically specified rubber (CN 4001 22 00)")),
    nm_svg_lignes(labs, list(ci, as), c("#9A4F12", "#2F6F8F"), c(t("Côte d’Ivoire", "Côte d’Ivoire"), t("Asie", "Asia")), langue),
    sprintf('<h3>%s</h3>', t("Écart Côte d’Ivoire / Asie, en %", "Côte d’Ivoire / Asia gap, in %")),
    nm_svg_barres(labs, dec, langue),
    sprintf('<p class="lecture"><b>%s</b> %s</p>', t("Lecture.", "Reading."), tx("lecture_prix")),
    sprintf('<p class="source">%s</p>', t(paste0("Source : Eurostat Comext (valeur en douane CIF, déclarant UE), calcul RubberSignal Technologies. Volume des 12 derniers mois : ", v$vol_12m, " t."),
                                          paste0("Source: Eurostat Comext (CIF customs value, EU reporter), RubberSignal Technologies calculation. Volume over the last 12 months: ", v$vol_12m, " t."))),
    pied, '</section>')

  # Page 3 : autres origines
  o <- d$t$afrique$origines
  lignes <- paste(vapply(o, function(x) {
    m <- x$mois[[length(x$mois)]]
    sprintf('<tr><td>%s</td><td class="n">%s</td><td class="n">%s</td><td class="n">%s</td><td class="n">%s</td></tr>',
      nm_esc(nm_apos(if (fr) x$nom_fr else x$nom_en)), nm_num(x$vol_tsnr_t, 0, langue), nm_num(x$prix_eur_kg, 2, langue),
      if (isTRUE(x$reference)) t("référence", "benchmark") else nm_pct(x$ecart_ci_pct, 1, langue, TRUE),
      if (isTRUE(x$reference)) t("référence", "benchmark") else nm_pct(m$ecart, 1, langue, TRUE))
  }, ""), collapse = "")
  per <- paste(nm_mois(d$t$afrique$debut, langue), "–", nm_mois(d$t$afrique$fin, langue))
  p3 <- paste0('<section class="page">', entete(t("Les autres origines africaines (RAPI-Afrique)", "Other African origins (RAPI-Afrique)"), "3/6"),
    sprintf('<table><tr><th>%s</th><th class="n">%s</th><th class="n">%s</th><th class="n">%s</th><th class="n">%s</th></tr>%s</table>',
      t("Origine", "Origin"), t("Volume TSNR (t)", "TSNR volume (t)"), t("Prix moyen rendu UE (€/kg)", "Average EU-delivered price (€/kg)"),
      t("Écart avec la CI, période", "Gap to CI, period"), t(paste("Écart avec la CI,", nm_mois(d$t$afrique$fin, langue)), paste("Gap to CI,", nm_mois(d$t$afrique$fin, langue))), lignes),
    sprintf('<p class="lecture">%s</p>', nm_esc(v$phrase_afrique)),
    sprintf('<p class="source">%s</p>', t(paste0("Période : ", per, ". Un mois n’est publié pour une origine qu’au-delà de 500 t entrées dans l’UE. Source : Eurostat Comext, calcul RubberSignal Technologies."),
                                          paste0("Period: ", per, ". A month is published for an origin only above 500 t entering the EU. Source: Eurostat Comext, RubberSignal Technologies calculation."))),
    pied, '</section>')

  # Page 4 : EUDR
  noms <- c(harbel = t("Harbel (Liberia)", "Harbel (Liberia)"), toupah = t("Toupah (Côte d’Ivoire)", "Toupah (Côte d’Ivoire)"),
            niete = t("Niété (Cameroun)", "Niété (Cameroon)"), soubre = t("Soubré (Côte d’Ivoire)", "Soubré (Côte d’Ivoire)"))
  le <- paste(vapply(d$e$bassins, function(b) sprintf(
    '<tr><td>%s</td><td class="n">%s</td><td class="n">%s</td><td class="n">%s</td><td class="n">%s</td><td class="n">%s</td></tr>',
    noms[[b$id]], nm_num(b$foret_2020_ha, 0, langue), nm_num(b$perte_apres_2020_foret_ha, 0, langue), nm_pct(b$part_perte_foret_pct, 1, langue),
    nm_num(b$hevea_2024_ha, 0, langue), nm_num(b$hevea_nouveau_sur_foret_2020_ha, 1, langue)), ""), collapse = "")
  img <- nm_image_base64(file.path(d$racine, "site/assets/sat/harbel_eudr.jpg"))
  p4 <- paste0('<section class="page">', entete(t("Le risque EUDR par zone de production", "EUDR risk by production area"), "4/6"),
    sprintf('<table><tr><th>%s</th><th class="n">%s</th><th class="n">%s</th><th class="n">%s</th><th class="n">%s</th><th class="n">%s</th></tr>%s</table>',
      t("Zone (≈ 28 000 ha)", "Area (≈ 28,000 ha)"), t("Forêt 2020 (ha)", "2020 forest (ha)"), t("Perdue 2021-2024 (ha)", "Lost 2021-2024 (ha)"),
      t("Part perdue", "Share lost"), t("Hévéa 2024 (ha)", "Rubber 2024 (ha)"), t("Nouvel hévéa sur forêt 2020 (ha)", "New rubber on 2020 forest (ha)"), le),
    if (!is.null(img)) sprintf('<figure><img src="%s" alt="%s"><figcaption>%s</figcaption></figure>', img,
      t("Vue satellite 2016 de la zone de Harbel avec couches EUDR", "2016 satellite view of the Harbel area with EUDR layers"),
      t("Zone de Harbel : vert = forêt 2020 ; bleu = hévéa 2024 ; rouge = perte de forêt après 2020 ; jaune = perte hors forêt.",
        "Harbel area: green = 2020 forest; blue = rubber 2024; red = forest loss after 2020; yellow = loss outside forest.")) else "",
    sprintf('<p class="lecture"><b>%s</b> %s</p>', t("Pour votre diligence raisonnée.", "For your due diligence."), tx("lecture_eudr")),
    sprintf('<p class="source">%s</p>', nm_esc(paste(d$e$sources$foret, "·", d$e$sources$pertes, "·", d$e$sources$hevea))),
    pied, '</section>')

  # Page 5 : Côte d'Ivoire amont
  ap <- d$ap[order(d$ap$mois), ]
  fin_ap <- as.Date(paste0(ap$mois[nrow(ap)], "-01"))
  mois12 <- format(seq(fin_ap, by = "-1 month", length.out = 12), "%Y-%m")[12:1]    # 12 mois calendaires, trous compris
  prix12 <- ap$prix_fcfa_kg[match(mois12, ap$mois)]
  rs <- d$t$rsci$historique; rsd <- rs[[length(rs)]]
  pc <- Filter(function(p) p$code == "CI", d$t$production$pays)[[1]]
  arts <- d$t$actualites$articles
  cle <- vapply(arts, function(a) paste(a$source, a$date), "")
  arts <- utils::head(arts[!duplicated(cle)], 5)                                  # une actualité par éditeur et par jour
  la <- paste(vapply(arts, function(a) sprintf("<li>%s <span class=\"src\">(%s, %s)</span></li>", nm_esc(a$titre), nm_esc(a$source), a$date), ""), collapse = "")
  p5 <- paste0('<section class="page">', entete(t("La Côte d’Ivoire en amont", "Côte d’Ivoire upstream"), "5/6"),
    sprintf('<h3>%s</h3>', t("Prix APROMAC (FCFA/kg), 12 derniers mois (n.d. = non disponible)", "APROMAC price (FCFA/kg), last 12 months (n/a = not available)")),
    nm_svg_barres(vapply(mois12, function(m) nm_mois_court(m, langue), ""), prix12, langue, haut = 170, couleur = "#2F6F8F", dec = 0),
    sprintf('<p class="lecture">%s</p>', t(
      paste0("Part du prix mondial qui revient au planteur (RSCI v2.1) : ", nm_pct(rsd$rsci_pct, 1, langue), " en ", nm_mois(rsd$mois, langue),
             ", pour une part officielle de ", rsd$part_officielle_pct, "\u00a0% du prix de référence net. Production 2024 : ", nm_num(pc$prod_t / 1e6, 2, langue),
             "\u00a0Mt (", nm_pct(pc$part_monde_pct, 1, langue), " du monde, ", nm_pct(pc$part_afrique_pct, 0, langue), " de l’Afrique ; FAOSTAT)."),
      paste0("Share of the world price reaching the farmer (RSCI v2.1): ", nm_pct(rsd$rsci_pct, 1, langue), " in ", nm_mois(rsd$mois, langue),
             ", against an official share of ", rsd$part_officielle_pct, "% of the net reference price. 2024 production: ", nm_num(pc$prod_t / 1e6, 2, langue),
             " Mt (", nm_pct(pc$part_monde_pct, 1, langue), " of the world, ", nm_pct(pc$part_afrique_pct, 0, langue), " of Africa; FAOSTAT)."))),
    sprintf('<h3>%s</h3><ul class="actu">%s</ul>', t("Actualités du mois", "News of the month"), la),
    sprintf('<p class="source">%s</p>', t("Prix APROMAC : communiqués relayés par la presse ivoirienne (deux sources exigées) ; prix bord-champ avant mai 2026, carreau usine depuis la réforme du 1er mai 2026. Actualités : titres et liens seulement.",
                                          "APROMAC prices: announcements reported by the Ivorian press (two sources required); farm-gate price before May 2026, factory-gate since the 1 May 2026 reform. News: headlines and links only.")),
    pied, '</section>')

  # Page 6 : méthode
  p6 <- paste0('<section class="page">', entete(t("EUDR ce mois-ci", "EUDR this month"), "6/6"),
    nm_veille(d, langue, date_note),
    sprintf('<h2 class="sous-titre">%s</h2>', t("Méthode et avertissements", "Method and disclaimers")),
    '<ul class="methode">',
    sprintf('<li>%s</li>', t("<b>Sources ouvertes seulement</b> : Eurostat Comext, FAOSTAT, JRC, Hansen (UMD), Forest Data Partnership (CC BY 4.0), Banque mondiale, BCE. Aucune cotation sous licence n’est reproduite.",
                              "<b>Open sources only</b>: Eurostat Comext, FAOSTAT, JRC, Hansen (UMD), Forest Data Partnership (CC BY 4.0), World Bank, ECB. No licensed quote is reproduced.")),
    sprintf('<li>%s</li>', t("<b>Nature de chaque valeur</b> : O = observée (douanes, FAO), E = estimée par calcul, T = relevé de presse confirmé.",
                              "<b>Nature of each value</b>: O = observed (customs, FAO), E = estimated by calculation, T = confirmed press record.")),
    sprintf('<li>%s</li>', t("<b>Méthodes publiques et versionnées</b>, inspirées des principes IOSCO pour les indices de référence : rubbersignal.com/methode.html.",
                              "<b>Public, versioned methods</b>, inspired by the IOSCO principles for benchmarks: rubbersignal.com/methode.html.")),
    sprintf('<li>%s</li>', t("<b>Indépendance</b> : ni intérêt dans le négoce ni dans les plantations. Les données confiées par un client n’alimentent aucun indice.",
                              "<b>Independence</b>: no interest in trading or plantations. Data shared by a client feeds no index.")),
    sprintf('<li>%s</li>', t("<b>Ce que cette note n’est pas</b> : ni un conseil d’investissement, ni une certification de conformité EUDR, ni une désignation d’acteur.",
                              "<b>What this note is not</b>: neither investment advice, nor an EUDR compliance certification, nor a designation of any actor.")),
    sprintf('<li>%s</li>', t("<b>Données de la note</b> : fournies dans le fichier Excel joint.", "<b>Data in this note</b>: provided in the attached Excel file.")),
    '</ul>',
    sprintf('<p class="contact">%s</p>', t("Questions, réclamations, abonnement : <b>contact@rubbersignal.com</b>", "Questions, complaints, subscription: <b>contact@rubbersignal.com</b>")),
    pied, '</section>')

  css <- '
  @page { size: A4; margin: 0; }
  * { box-sizing: border-box; }
  body { margin: 0; background: #ECE8DC; font-family: "Segoe UI", Arial, sans-serif; color: #2B3631; font-size: 10.5pt; line-height: 1.45; }
  .page { width: 210mm; min-height: 297mm; margin: 8mm auto; background: #FBFAF6; padding: 14mm 16mm 18mm; position: relative; page-break-after: always; }
  .tete { display: flex; justify-content: space-between; font-size: 8.5pt; color: #6B746F; border-bottom: 1px solid #C9C2AE; padding-bottom: 2mm; margin-bottom: 5mm; }
  .projet { background: #9A4F12; color: #FBFAF6; font-weight: 600; text-align: center; padding: 2mm; margin-bottom: 4mm; font-size: 9pt; }
  h2 { font-size: 17pt; color: #14261F; margin: 0 0 4mm; }
  h3 { font-size: 11pt; color: #14261F; margin: 5mm 0 2mm; }
  .sur { font-size: 12pt; color: #9A4F12; font-weight: 600; margin: -2mm 0 5mm; }
  .chiffres { display: flex; gap: 6mm; margin: 4mm 0 6mm; }
  .chiffres div { flex: 1; border-top: 2px solid #9A4F12; padding-top: 2mm; }
  .chiffres b { display: block; font-size: 22pt; color: #14261F; }
  .chiffres span { font-size: 9pt; color: #5B6660; }
  .synthese li { margin-bottom: 2mm; }
  .signature { font-size: 8.5pt; color: #6B746F; margin-top: 6mm; }
  table { width: 100%; border-collapse: collapse; font-size: 9.5pt; margin: 2mm 0 4mm; }
  th { text-align: left; color: #14261F; border-bottom: 1.5px solid #14261F; padding: 1.5mm 1mm; font-size: 8.5pt; }
  td { border-bottom: 1px solid #E3DED0; padding: 1.5mm 1mm; }
  .n { text-align: right; }
  .lecture { background: #F1EEE4; padding: 3mm 4mm; border-left: 3px solid #2F6F8F; }
  .source { font-size: 8pt; color: #6B746F; }
  .legende { font-size: 8.5pt; color: #5B6660; margin: 0; }
  .leg { margin-right: 4mm; } .leg i { display: inline-block; width: 10px; height: 10px; margin-right: 4px; vertical-align: middle; }
  figure { margin: 3mm 0; } figure img { width: 100%; max-height: 95mm; object-fit: cover; }
  figcaption { font-size: 8pt; color: #5B6660; }
  .actu li { margin-bottom: 1.5mm; } .src { color: #6B746F; font-size: 8.5pt; }
  .methode li { margin-bottom: 1.8mm; font-size: 9.5pt; }
  .veille li { margin-bottom: 2mm; }
  h2.sous-titre { font-size: 13pt; margin-top: 7mm; border-top: 1px solid #C9C2AE; padding-top: 4mm; }
  .contact { margin-top: 8mm; font-size: 11pt; }
  .pied { position: absolute; left: 16mm; right: 16mm; bottom: 8mm; display: flex; justify-content: space-between; font-size: 7.5pt; color: #6B746F; border-top: 1px solid #C9C2AE; padding-top: 1.5mm; }
  @media print { body { background: none; } .page { margin: 0; } }'
  titre <- paste0("RubberSignal Technologies · ", t("Note mensuelle", "Monthly note"), " n°\u00a0", numero)
  paste0('<!doctype html><html lang="', langue, '"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width, initial-scale=1">',
         '<meta name="robots" content="noindex, nofollow">',
         '<meta http-equiv="Content-Security-Policy" content="default-src \'none\'; img-src \'self\' data:; style-src \'unsafe-inline\'">',
         '<title>', nm_esc(titre), '</title><style>', css, '</style></head><body>', p1, p2, p3, p4, p5, p6, '</body></html>')
}

# ---- Annexe Excel ---------------------------------------------------------
nm_excel <- function(d, chemin) {
  if (!requireNamespace("openxlsx", quietly = TRUE)) { message("openxlsx absent : annexe Excel non produite"); return(invisible(FALSE)) }
  r <- d$t$rapi$mois
  rapi <- data.frame(mois = vapply(r, function(m) m$p, ""), volume_t = vapply(r, function(m) m$vol_t, 0),
                     ci_eur_kg = vapply(r, function(m) m$ci_eur, 0), asie_eur_kg = vapply(r, function(m) m$asie_eur, 0),
                     ecart_pct = vapply(r, function(m) m$decote, 0))
  afr <- do.call(rbind, lapply(d$t$afrique$origines, function(x) data.frame(origine = x$nom_fr, volume_tsnr_t = x$vol_tsnr_t,
                                prix_eur_kg = x$prix_eur_kg, ecart_ci_pct = x$ecart_ci_pct)))
  eudr <- do.call(rbind, lapply(d$e$bassins, function(b) data.frame(zone = b$id, surface_ha = b$surface_ha, foret_2020_ha = b$foret_2020_ha,
                                perte_apres_2020_foret_ha = b$perte_apres_2020_foret_ha, part_perdue_pct = b$part_perte_foret_pct,
                                hevea_2020_ha = b$hevea_2020_ha, hevea_2024_ha = b$hevea_2024_ha,
                                nouvel_hevea_sur_foret_2020_ha = b$hevea_nouveau_sur_foret_2020_ha)))
  ap <- d$ap[order(d$ap$mois), c("mois", "prix_fcfa_kg", "type", "source", "url")]
  lisez <- data.frame(information = c("RubberSignal Technologies, note mensuelle : données de la note", "Sources : Eurostat Comext, JRC, Hansen (UMD), Forest Data Partnership, APROMAC (presse), FAOSTAT",
                                      "Licences : séries ouvertes uniquement ; aucune cotation sous licence", "Contact : contact@rubbersignal.com"))
  openxlsx::write.xlsx(list(Lisez_moi = lisez, RAPI_CI = rapi, RAPI_Afrique = afr, EUDR = eudr, APROMAC = ap), chemin, overwrite = TRUE)
  invisible(TRUE)
}

# ---- PDF (Chrome ou Edge sans interface) ----------------------------------
nm_pdf <- function(html, pdf) {
  nav <- c(Sys.getenv("RS_NAVIGATEUR"), "C:/Program Files/Google/Chrome/Application/chrome.exe",
           "C:/Program Files (x86)/Microsoft/Edge/Application/msedge.exe", Sys.which("google-chrome"), Sys.which("chromium"))
  nav <- nav[nzchar(nav) & file.exists(nav)][1]
  if (is.na(nav)) { message("Aucun navigateur trouvé : PDF non produit"); return(invisible(FALSE)) }
  url <- paste0("file:///", utils::URLencode(gsub("\\\\", "/", normalizePath(html))))
  if (file.exists(pdf)) file.remove(pdf)
  win <- .Platform$OS.type == "windows"
  cmd <- if (win) utils::shortPathName(nav) else nav            # chemins sans espace sous Windows
  sortie <- normalizePath(pdf, mustWork = FALSE)
  if (win) sortie <- file.path(utils::shortPathName(dirname(sortie)), basename(sortie))
  system2(cmd, c("--headless=new", "--disable-gpu", "--no-pdf-header-footer",
                 paste0("--print-to-pdf=", sortie), url), stdout = FALSE, stderr = FALSE)
  invisible(file.exists(pdf))
}

if (sys.nframe() == 0) {
  args <- commandArgs(trailingOnly = TRUE)
  numero <- suppressWarnings(as.integer(args[!startsWith(args, "--")][1])); if (is.na(numero)) numero <- 0L
  d <- nm_charger(".")
  dir_out <- "output/notes"; dir.create(dir_out, recursive = TRUE, showWarnings = FALSE)
  # Garde-fou : une note au statut « projet » n'est jamais écrite dans le site public
  dir_web <- if (nm_statut_valide(d, numero)) file.path("site/notes", paste0("n", numero)) else file.path(dir_out, paste0("n", numero, "_projet"))
  dir.create(dir_web, recursive = TRUE, showWarnings = FALSE)
  for (lg in c("fr", "en")) {
    h <- nm_html(d, numero, lg)
    f <- file.path(dir_web, paste0(lg, ".html"))
    con <- file(f, open = "wb"); writeBin(charToRaw(enc2utf8(h)), con); close(con)
    cat("Écrit :", f, "\n")
    if ("--pdf" %in% args) {
      p <- file.path(dir_out, sprintf("RubberSignal_note_n%d_%s.pdf", numero, lg))
      if (nm_pdf(f, p)) cat("Écrit :", p, "\n")
    }
  }
  x <- file.path(dir_out, sprintf("RubberSignal_note_n%d_donnees.xlsx", numero))
  if (nm_excel(d, x)) cat("Écrit :", x, "\n")
  cat("Statut des textes :", if (nm_statut_valide(d, numero)) "validés" else "PROJET (bandeau affiché, ne pas diffuser)", "\n")
}
