# =============================================================
# RUBBERSIGNAL TECHNOLOGIES — Note mensuelle « Caoutchouc africain : prix et risques EUDR »
# Version : 1.1 (10/12/2026), corrections du contrôle gardien du 10/12/2026.
#           1.0 (29/11/2026), maquette validée par l'évaluateur le 29/11/2026.
# Principe : la note relit les MÊMES données publiques que le site
#   (site/data/terminal.json, site/data/eudr_bassins.js, data/reference/prix_apromac.csv) :
#   séries sous licence libre seulement, déjà contrôlées par la garde licence.
#   Chaque chiffre porte sa période, sa source, la date de la source et son code
#   de nature (methode.html §1 : T, O, D, E, J). Méthode : « Note mensuelle v1 » (§7).
# Textes d'analyse : data/reference/note_mensuelle.csv (rédigés, puis relus par
#   l'évaluateur), avec des repères {…} remplacés par les valeurs calculées ici.
# APROMAC : un mois n'est publié en valeur que si sa colonne « confirmation » vaut
#   « 2 sources » ou « exception documentee » ; sinon « non confirmé », sans chiffre.
# Garde-fou de publication : la note n'est écrite dans site/notes/n<numero> que si
#   (1) tous ses textes ET la veille EUDR sont au statut « valide », et
#   (2) data/reference/validations.csv contient une ligne dont le commentaire
#       commence par « note n<numero> » (ex. « note n0 : textes, veille, données S51 »),
#       décision valide ou valide_avec_reserves (mettre semaine = 0 : la ligne ne
#       doit pas valider une publication hebdomadaire).
#   Sinon tout (HTML, PDF, Excel) va dans output/notes/n<numero>_projet (non suivi
#   par git) avec le bandeau PROJET, et une ancienne version de site/notes/n<numero>
#   est retirée du site : déplacée (pas supprimée) dans output/notes/retraits/.
# Sorties si publiable : site/notes/n<numero>/fr.html et en.html (page web non indexée),
#           output/notes/RubberSignal_note_n<numero>_<langue>.pdf (si --pdf, Chrome ou Edge),
#           output/notes/RubberSignal_note_n<numero>_donnees.xlsx (si openxlsx est installé).
# Usage   : Rscript scripts/10_note_mensuelle.R 0 [--pdf]
# =============================================================

NM_VERSION <- "Note mensuelle v1"
MOIS_FR <- c("janvier", "février", "mars", "avril", "mai", "juin", "juillet", "août", "septembre", "octobre", "novembre", "décembre")
MOIS_EN <- c("January", "February", "March", "April", "May", "June", "July", "August", "September", "October", "November", "December")
NM_CONFIRMATIONS <- c("2 sources", "exception documentee", "non confirme")
NM_VALIDATION_COLS <- c("annee", "semaine", "date_validation", "evaluateur", "decision", "commentaire")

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
# Période « avril – septembre 2026 » (même année) ou « novembre 2025 – janvier 2026 »
nm_periode <- function(debut, fin, langue) {
  if (debut == fin) return(nm_mois(fin, langue))
  if (substr(debut, 1, 4) == substr(fin, 1, 4))
    return(paste((if (langue == "fr") MOIS_FR else MOIS_EN)[as.integer(substr(debut, 6, 7))], "–", nm_mois(fin, langue)))
  paste(nm_mois(debut, langue), "–", nm_mois(fin, langue))
}
# Liste de mois groupés par année : « janvier, février, août 2026 ; décembre 2025 »
nm_liste_mois <- function(ps, langue) {
  if (length(ps) == 0) return("")
  ps <- sort(unique(ps)); an <- substr(ps, 1, 4)
  paste(vapply(unique(an), function(a) paste(paste((if (langue == "fr") MOIS_FR else MOIS_EN)[as.integer(substr(ps[an == a], 6, 7))],
                                                   collapse = ", "), a), ""), collapse = if (langue == "fr") " ; " else "; ")
}
# Dates sans dépendre de la locale du poste : 02/12/2026 (fr) ou 2 December 2026 (en)
nm_date <- function(x, langue) {
  x <- as.Date(x); if (length(x) == 0 || is.na(x)) return("–")
  if (langue == "fr") return(format(x, "%d/%m/%Y"))
  sprintf("%d %s %s", as.integer(format(x, "%d")), MOIS_EN[as.integer(format(x, "%m"))], format(x, "%Y"))
}
nm_date_longue <- function(x, langue) {        # 30 décembre 2026 / 30 December 2026
  x <- as.Date(x); if (length(x) == 0 || is.na(x)) return("–")
  j <- as.integer(format(x, "%d")); m <- as.integer(format(x, "%m"))
  if (langue == "fr") sprintf("%s %s %s", if (j == 1) "1er" else j, MOIS_FR[m], format(x, "%Y"))
  else sprintf("%d %s %s", j, MOIS_EN[m], format(x, "%Y"))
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
nm_mois_suivant <- function(p, k = 1) format(seq(as.Date(paste0(p, "-01")), by = paste(k, "month"), length.out = 2)[2], "%Y-%m")

# ---- Données --------------------------------------------------------------
nm_validations_lire <- function(f) {
  vide <- as.data.frame(setNames(replicate(length(NM_VALIDATION_COLS), character(), simplify = FALSE), NM_VALIDATION_COLS),
                        stringsAsFactors = FALSE)
  if (!file.exists(f)) return(vide)
  v <- utils::read.csv(f, colClasses = "character", na.strings = "", stringsAsFactors = FALSE, encoding = "UTF-8")
  if (!all(NM_VALIDATION_COLS %in% names(v))) stop("validations.csv : colonnes attendues : ", paste(NM_VALIDATION_COLS, collapse = ", "))
  v[, NM_VALIDATION_COLS, drop = FALSE]
}

nm_charger <- function(racine = ".") {
  f <- function(...) file.path(racine, ...)
  t <- jsonlite::fromJSON(f("site/data/terminal.json"), simplifyVector = FALSE)
  e_txt <- paste(readLines(f("site/data/eudr_bassins.js"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  e <- jsonlite::fromJSON(sub(";[[:space:]]*$", "", sub("^window.RS_EUDR = ", "", e_txt)), simplifyVector = FALSE)
  ap <- utils::read.csv(f("data/reference/prix_apromac.csv"), stringsAsFactors = FALSE, encoding = "UTF-8")
  if (!"confirmation" %in% names(ap)) stop("prix_apromac.csv : colonne « confirmation » absente (2 sources / exception documentee / non confirme)")
  bad <- !ap$confirmation %in% NM_CONFIRMATIONS
  if (any(bad)) stop("prix_apromac.csv : confirmation inconnue ligne(s) ", paste(which(bad), collapse = ", "))
  tx <- utils::read.csv(f("data/reference/note_mensuelle.csv"), stringsAsFactors = FALSE, encoding = "UTF-8")
  ve <- utils::read.csv(f("data/reference/eudr_veille.csv"), stringsAsFactors = FALSE, encoding = "UTF-8")
  zs <- if (file.exists(f("data/reference/zones_satellite.csv")))
    utils::read.csv(f("data/reference/zones_satellite.csv"), stringsAsFactors = FALSE, encoding = "UTF-8") else NULL
  list(t = t, e = e, ap = ap, tx = tx, ve = ve, zs = zs, val = nm_validations_lire(f("data/reference/validations.csv")), racine = racine)
}

# Nom d'une zone EUDR : champ nom_fr / nom_en de eudr_bassins.js s'il existe, sinon la
# localité du titre de data/reference/zones_satellite.csv (partie avant « : », jamais
# le nom de l'exploitant). Aucun nom trouvé : arrêt (pas de nom inventé).
nm_zone_nom <- function(d, b, langue) {
  n <- b[[if (langue == "fr") "nom_fr" else "nom_en"]]
  if (!is.null(n) && nzchar(n)) return(nm_apos(n))
  z <- d$zs
  if (!is.null(z) && b$id %in% z$id) {
    ti <- z[[if (langue == "fr") "titre_fr" else "titre_en"]][match(b$id, z$id)]
    loc <- trimws(sub("\\s*:.*$", "", ti))
    return(nm_apos(sub("^([^,]+),\\s*(.+)$", "\\1 (\\2)", loc)))
  }
  stop("nom de la zone EUDR introuvable pour « ", b$id, " » (eudr_bassins.js ou zones_satellite.csv)")
}

# Années de perte couvertes par l'indicateur (ex. « 2021-2024 »)
nm_annees_pertes <- function(d) {
  a <- sort(as.integer(unlist(lapply(d$e$bassins, function(b) names(b$perte_foret_par_an)))))
  if (length(a) == 0) stop("eudr_bassins.js : années de perte absentes")
  paste0(min(a), "-", max(a))
}

# APROMAC : mois publiables (2 sources ou exception documentée), source sans commentaire interne
nm_source_publique <- function(s) {
  s <- gsub("\\s*\\([^()]*(SOURCE UNIQUE|a verifier|source faible|a confirmer|exception|non officielle)[^()]*\\)", "", s, ignore.case = TRUE)
  trimws(gsub("\\s*-\\s*a confirmer.*$", "", s, ignore.case = TRUE))
}
nm_apromac <- function(d) {
  ap <- d$ap[order(d$ap$mois), ]
  ap$publiable <- ap$confirmation %in% c("2 sources", "exception documentee")
  ap
}
nm_mois_note <- function(date_note) format(as.Date(date_note), "%Y-%m")
# 12 mois calendaires terminés au mois de la note : publié / non confirmé / absent
nm_apromac_fenetre <- function(d, date_note) {
  fin <- as.Date(paste0(nm_mois_note(date_note), "-01"))
  mois <- format(seq(fin, by = "-1 month", length.out = 12), "%Y-%m")[12:1]
  ap <- nm_apromac(d); i <- match(mois, ap$mois)
  statut <- ifelse(is.na(i), "absent", ifelse(ap$publiable[i], "publie", "non_confirme"))
  data.frame(mois = mois, statut = statut, prix = ifelse(statut == "publie", ap$prix_fcfa_kg[i], NA_real_),
             confirmation = ap$confirmation[i], type = ap$type[i], stringsAsFactors = FALSE)
}
nm_apromac_dernier <- function(d, date_note) {
  ap <- nm_apromac(d); ap <- ap[ap$publiable & ap$mois <= nm_mois_note(date_note), ]
  if (nrow(ap) == 0) return(NULL)
  ap[nrow(ap), ]
}
# Rupture bord champ -> carreau usine : premier mois « carreau usine » précédé d'un mois « bord champ »
nm_apromac_rupture <- function(d) {
  ap <- nm_apromac(d)
  cu <- ap$mois[grepl("^carreau usine", ap$type)]; bc <- ap$mois[grepl("^bord champ", ap$type)]
  if (length(cu) == 0 || length(bc) == 0 || min(cu) < max(bc)) return(NA_character_)
  min(cu)
}
# RSCI : dernier mois dont le prix APROMAC est publiable
nm_rsci_dernier <- function(d, date_note) {
  ok <- nm_apromac(d); ok <- ok$mois[ok$publiable & ok$mois <= nm_mois_note(date_note)]
  h <- Filter(function(x) x$mois %in% ok, d$t$rsci$historique)
  if (length(h) == 0) return(NULL)
  h[[length(h)]]
}
nm_echeance_grandes <- function(d) {
  v <- d$ve[d$ve$type == "echeance" & grepl("grandes", d$ve$texte_fr, ignore.case = TRUE), ]
  if (nrow(v) == 0) return(NULL)
  min(as.Date(v$date))
}
nm_zone_perte_max <- function(d) {
  p <- vapply(d$e$bassins, function(b) b$part_perte_foret_pct, numeric(1))
  d$e$bassins[[which.max(p)]]
}

# Valeurs qui remplacent les {repères} des textes (NULL = repère absent : arrêt s'il est utilisé)
nm_valeurs <- function(d, langue, date_note = Sys.Date()) {
  r <- d$t$rapi$mois; n <- length(r)
  der <- r[[n]]; dern12 <- r[max(1, n - 11):n]
  dec <- vapply(dern12, function(m) m$decote, numeric(1))
  vol12 <- sum(vapply(dern12, function(m) m$vol_t, numeric(1)))
  val12 <- sum(vapply(dern12, function(m) m$vol_t * 1000 * m$ci_eur, numeric(1)))
  # Valeur d'un point d'écart : l'écart est rapporté au composite Asie (methode.html §2),
  # donc 1 point = 1 % du prix Asie sur le volume ivoirien des 12 derniers mois.
  point <- sum(vapply(dern12, function(m) m$vol_t * 1000 * m$asie_eur, numeric(1))) / 100
  o <- d$t$afrique$origines
  vt <- vapply(o, function(x) x$vol_tsnr_t, numeric(1))
  ci <- vt[vapply(o, function(x) x$code == "CI", logical(1))]
  hb <- Filter(function(b) b$id == "harbel", d$e$bassins)
  zm <- nm_zone_perte_max(d)
  hn <- vapply(d$e$bassins, function(b) b$hevea_nouveau_sur_foret_2020_ha, numeric(1))
  apd <- nm_apromac_dernier(d, date_note)
  ech <- nm_echeance_grandes(d)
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
  part_ci <- nm_pct(100 * ci / sum(vt), 0, langue)
  v <- list(mois_dernier = nm_mois(der$p, langue),
       ci_eur = nm_num(der$ci_eur, 2, langue), asie_eur = nm_num(der$asie_eur, 2, langue),
       decote_abs = nm_pct(abs(der$decote), 1, langue), decote = nm_pct(der$decote, 1, langue),
       decote_min = nm_pct(min(dec), 1, langue), decote_max = nm_pct(max(dec), 1, langue),
       decote_moy12 = nm_pct(mean(dec), 1, langue),
       valeur_point = if (langue == "fr") paste0(nm_num(point / 1e6, 1, langue), "\u00a0M€") else paste0("€", nm_num(point / 1e6, 1, langue), "M"),
       valeur_point_meur = nm_num(point / 1e6, 1, langue),
       vol_12m = nm_num(vol12, 0, langue), valeur_12m = val12,
       part_ci_afrique = part_ci, part_ci = part_ci,
       periode_part_ci = nm_periode(d$t$afrique$debut, d$t$afrique$fin, langue),
       n_origines_afrique = length(o),
       phrase_afrique = phrase_afr,
       harbel_pct = if (length(hb) == 1) nm_pct(hb[[1]]$part_perte_foret_pct, 1, langue) else NULL,
       zone_perte_max = nm_zone_nom(d, zm, langue), zone_perte_max_pct = nm_pct(zm$part_perte_foret_pct, 1, langue),
       n_zones = length(d$e$bassins), annees_pertes = nm_annees_pertes(d),
       hevea_nouveau_min_ha = nm_num(min(hn), 1, langue), hevea_nouveau_max_ha = nm_num(max(hn), 1, langue),
       echeance_eudr_grandes = if (!is.null(ech)) nm_date_longue(ech, langue) else NULL,
       maj_eurostat = nm_date(d$t$rapi$maj_eurostat, langue),
       apromac_mois = if (!is.null(apd)) nm_mois(apd$mois, langue) else NULL,
       apromac_prix = if (!is.null(apd)) nm_num(apd$prix_fcfa_kg, 0, langue) else NULL,
       apromac_date = if (!is.null(apd) && !is.na(apd$date_publication) && nzchar(apd$date_publication)) nm_date(apd$date_publication, langue) else NULL,
       periode_12 = paste(nm_mois(dern12[[1]]$p, langue), "–", nm_mois(der$p, langue)))
  Filter(Negate(is.null), v)
}

nm_texte <- function(d, numero, langue, bloc, v, obligatoire = TRUE) {
  x <- d$tx[d$tx$numero == numero & d$tx$langue == langue & d$tx$bloc == bloc, ]
  if (nrow(x) == 0 && !obligatoire) return(NULL)
  if (nrow(x) != 1) stop("texte manquant : n°", numero, " ", langue, " ", bloc)
  s <- x$texte
  for (k in names(v)) s <- gsub(paste0("{", k, "}"), as.character(v[[k]]), s, fixed = TRUE)
  if (grepl("\\{[a-z_0-9]+\\}", s)) stop("repère non remplacé dans ", bloc, " : ", s)
  s
}
# Textes ET veille au statut « valide » ; un numéro sans aucun texte n'est jamais valide
nm_statut_valide <- function(d, numero) {
  s <- d$tx$statut[d$tx$numero == numero]
  length(s) > 0 && all(s == "valide") && nrow(d$ve) > 0 && all(d$ve$statut == "valide")
}
# Ligne du registre data/reference/validations.csv pour la note (dernière ligne qui la cite)
nm_validation_note <- function(d, numero) {
  v <- d$val
  if (is.null(v) || nrow(v) == 0) return(NULL)
  motif <- sprintf("^\\s*note\\s*n\\s*(°|º|o)?\\s*%d(\\D|$)", as.integer(numero))
  l <- v[!is.na(v$commentaire) & grepl(motif, v$commentaire, ignore.case = TRUE, perl = TRUE), , drop = FALSE]
  if (nrow(l) == 0) return(NULL)
  l <- l[nrow(l), ]
  list(ok = l$decision %in% c("valide", "valide_avec_reserves"), decision = l$decision, date = l$date_validation, evaluateur = l$evaluateur)
}
nm_publiable <- function(d, numero) nm_statut_valide(d, numero) && isTRUE(nm_validation_note(d, numero)$ok)

# Rubrique « EUDR ce mois-ci » : échéances à venir, puis consignes et classement, chacun sourcé
nm_veille <- function(d, langue, date_note) {
  fr <- langue == "fr"; v <- d$ve; v$d <- as.Date(v$date)
  src <- if (!fr && "source_en" %in% names(v)) ifelse(is.na(v$source_en) | !nzchar(v$source_en), v$source, v$source_en) else v$source
  v$src <- src
  ech <- v[v$type == "echeance" & v$d >= as.Date(date_note), ]; ech <- ech[order(ech$d), ]
  aut <- v[v$type != "echeance", ]; aut <- aut[order(aut$d, decreasing = TRUE), ]
  ligne <- function(x) sprintf('<li><b>%s</b> · %s <span class="src">(%s)</span></li>',
    nm_date(x$d, langue), nm_esc(if (fr) x$texte_fr else x$texte_en), nm_esc(x$src))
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
# statut par barre : "ok", "nd" (non disponible) ou "nc" (non confirmé) ; un emplacement
# sans valeur porte toujours son mois et sa mention, jamais de chiffre.
# rupture : indice de la première barre après une rupture de série (trait pointillé).
nm_svg_barres <- function(x_lab, v, langue, larg = 700, haut = 190, couleur = "#2F6F8F", fort = "#9A4F12", suffixe = "", dec = 1,
                          statut = NULL, tous_labels = FALSE, rupture = NA_integer_, rupture_txt = c("", "")) {
  ml <- 52; mr <- 16; mt <- 22; mb <- 46
  n <- length(v)
  if (is.null(statut)) statut <- ifelse(is.na(v), "nd", "ok")
  v[statut != "ok"] <- NA
  lo <- min(0, v, na.rm = TRUE); hi <- max(0, v, na.rm = TRUE); if (hi == lo) hi <- lo + 1
  Y <- function(z) mt + (hi - z) / (hi - lo) * (haut - mt - mb)
  w <- (larg - ml - mr) / n
  fs <- if (tous_labels) 10 else 11
  dernier_ok <- suppressWarnings(max(which(statut == "ok")))
  g <- sprintf('<line x1="%d" x2="%d" y1="%.1f" y2="%.1f" stroke="#14261F"/>', ml, larg - mr, Y(0), Y(0))
  for (i in seq_len(n)) {
    x0 <- ml + (i - 1) * w + w * 0.18; xc <- x0 + w * 0.32
    lab <- tous_labels || (n - i) %% 3 == 0 || i == n || statut[i] != "ok"
    if (lab) g <- c(g, sprintf('<text x="%.1f" y="%d" text-anchor="middle" font-size="%d" fill="#5B6660">%s</text>', xc, haut - 10, fs, x_lab[i]))
    if (statut[i] == "nc") {
      l <- if (langue == "fr") c("non", "confirmé") else c("not", "confirmed")
      g <- c(g, sprintf('<text x="%.1f" y="%.1f" text-anchor="middle" font-size="9" fill="#9A4F12"><tspan x="%.1f">%s</tspan><tspan x="%.1f" dy="10">%s</tspan></text>',
                        xc, Y(0) - 15, xc, l[1], xc, l[2]))
      next
    }
    if (statut[i] == "nd") {
      g <- c(g, sprintf('<text x="%.1f" y="%.1f" text-anchor="middle" font-size="10" fill="#9AA39E">%s</text>', xc, Y(0) - 4,
                        if (langue == "fr") "n.d." else "n/a"))
      next
    }
    y0 <- min(Y(0), Y(v[i])); h <- abs(Y(v[i]) - Y(0))
    col <- if (i == dernier_ok) fort else couleur
    g <- c(g, sprintf('<rect x="%.1f" y="%.1f" width="%.1f" height="%.1f" fill="%s"/>', x0, y0, w * 0.64, max(h, 1), col))
    if (tous_labels || (n - i) %% 3 == 0 || i == n || i == dernier_ok) {
      ty <- if (v[i] < 0) Y(v[i]) + 13 else Y(v[i]) - 4
      g <- c(g, sprintf('<text x="%.1f" y="%.1f" text-anchor="middle" font-size="10.5" font-weight="600" fill="%s">%s</text>',
                        xc, ty, col, paste0(nm_num(v[i], dec, langue), suffixe)))
    }
  }
  if (!is.na(rupture) && rupture > 1 && rupture <= n) {
    xr <- ml + (rupture - 1) * w
    g <- c(g, sprintf('<line class="rupture" x1="%.1f" x2="%.1f" y1="%d" y2="%.1f" stroke="#14261F" stroke-dasharray="4 3"/>', xr, xr, mt - 6, Y(0)),
           sprintf('<text x="%.1f" y="%d" text-anchor="end" font-size="9" fill="#14261F">%s</text>', xr - 4, mt - 10, rupture_txt[1]),
           sprintf('<text x="%.1f" y="%d" text-anchor="start" font-size="9" fill="#14261F">%s</text>', xr + 4, mt - 10, rupture_txt[2]))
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
  v <- nm_valeurs(d, langue, date_note); tx <- function(b) nm_esc(nm_texte(d, numero, langue, b, v))
  publiable <- nm_publiable(d, numero)
  r <- d$t$rapi$mois; n <- length(r); dern <- r[max(1, n - 23):n]
  rev_p <- vapply(dern, function(m) m$p, "")[vapply(dern, function(m) isTRUE(m$revise), logical(1))]
  labs <- vapply(dern, function(m) paste0(nm_mois_court(m$p, langue), if (isTRUE(m$revise)) "*" else ""), "")
  bandeau <- if (!publiable) sprintf('<div class="projet">%s</div>',
    t("PROJET — en attente de relecture par l’évaluateur : ne pas diffuser", "DRAFT — awaiting the assessor’s review: do not circulate")) else ""
  entete <- function(titre, p) sprintf('<header class="tete"><span>RubberSignal Technologies · %s n°\u00a0%d</span><span>%s</span></header>%s<h2>%s</h2>',
    t("Note mensuelle", "Monthly note"), numero, p, bandeau, titre)
  pied <- sprintf('<footer class="pied"><span>%s</span><span>contact@rubbersignal.com · rubbersignal.com</span></footer>',
    t("Information de marché, ni conseil d’investissement ni certification EUDR.", "Market information, neither investment advice nor EUDR certification."))
  der <- r[[n]]
  maj <- nm_date(d$t$rapi$maj_eurostat, langue)
  vm <- d$t$meta$versions_methode
  ver <- list(rapi_ci = vm$rapi_ci %||% d$t$rapi$version, rapi_afrique = vm$rapi_afrique %||% d$t$afrique$version,
              rsci = vm$rsci %||% d$t$rsci$version, faostat = vm$faostat %||% d$t$production$version, eudr = d$e$version)
  if (any(vapply(ver, is.null, logical(1)))) stop("version de méthode absente des données : ", paste(names(ver)[vapply(ver, is.null, logical(1))], collapse = ", "))
  fiche <- function(s) sprintf('<small class="fiche">%s</small>', s)

  # Page 1 : l'essentiel
  zm <- nm_zone_perte_max(d); pertes <- nm_annees_pertes(d); nz <- length(d$e$bassins)
  p1 <- paste0('<section class="page">', entete(t("L’essentiel", "Key points"), "1/6"),
    sprintf('<p class="sur">%s</p>', t("Caoutchouc africain : prix et risques EUDR", "African rubber: prices and EUDR risks")),
    '<div class="chiffres">',
    sprintf('<div><b>%s</b><span>%s</span>%s</div>', v$decote, t(paste("écart Côte d’Ivoire / Asie,", v$mois_dernier), paste("Côte d’Ivoire / Asia gap,", v$mois_dernier)),
            fiche(t(paste0("E · Eurostat Comext, mise à jour du ", maj, " · ", ver$rapi_ci), paste0("E · Eurostat Comext, updated ", maj, " · ", ver$rapi_ci)))),
    sprintf('<div><b>%s</b><span>%s</span>%s</div>', if (fr) paste0(v$ci_eur, "\u00a0€/kg") else paste0("€", v$ci_eur, "/kg"),
            t(paste("prix du caoutchouc ivoirien rendu UE,", v$mois_dernier), paste("EU-delivered price of Ivorian rubber,", v$mois_dernier)),
            fiche(t(paste0("T · Eurostat Comext, mise à jour du ", maj), paste0("T · Eurostat Comext, updated ", maj)))),
    sprintf('<div><b>%s</b><span>%s</span>%s</div>', nm_pct(zm$part_perte_foret_pct, 1, langue),
            t(sprintf("forêt 2020 perdue en %s, zone de %s : part perdue la plus élevée des %d zones suivies", pertes, nm_zone_nom(d, zm, langue), nz),
              sprintf("2020 forest lost in %s, %s area: highest share lost of the %d areas tracked", pertes, nm_zone_nom(d, zm, langue), nz)),
            fiche(t(paste0("E · calcul du ", nm_date(d$e$date_calcul, langue), " · ", ver$eudr), paste0("E · calculated ", nm_date(d$e$date_calcul, langue), " · ", ver$eudr)))),
    '</div>',
    sprintf('<p class="source">%s</p>', t(
      paste0("Dernière valeur disponible des douanes : ", v$mois_dernier, " (Eurostat Comext, mise à jour du ", maj, "). Nature : T = transaction en douane, E = estimation calculée (voir page 6)."),
      paste0("Latest customs value available: ", v$mois_dernier, " (Eurostat Comext, updated ", maj, "). Nature: T = customs transaction, E = calculated estimate (see page 6)."))),
    sprintf('<h3>%s</h3><ul class="synthese">%s</ul>', t("Ce qu’il faut retenir", "What to remember"),
            paste(sprintf("<li>%s</li>", vapply(paste0("synthese_", 1:5), tx, "")), collapse = "")),
    sprintf('<p class="signature">%s %s · %s%s · %s</p>', t("Note du", "Note of"), nm_date(date_note, langue),
            t("Évaluateur : Martial Sahiri", "Assessor: Martial Sahiri"),
            if (publiable) { vn <- nm_validation_note(d, numero); t(paste0(", validée le ", nm_date(vn$date, "fr")), paste0(", validated on ", nm_date(vn$date, "en"))) } else "",
            paste0(t("Méthodes : ", "Methods: "), paste(c(ver$rapi_ci, ver$rapi_afrique, ver$eudr, ver$rsci, ver$faostat, NM_VERSION), collapse = ", "))),
    pied, '</section>')

  # Page 2 : le prix
  ci <- vapply(dern, function(m) m$ci_eur, numeric(1)); as <- vapply(dern, function(m) m$asie_eur, numeric(1))
  dec <- vapply(dern, function(m) m$decote, numeric(1))
  per_g <- nm_periode(dern[[1]]$p, der$p, langue)
  r12 <- r[max(1, n - 11):n]
  fl <- vapply(r12, function(m) m$p, "")[vapply(r12, function(m) isTRUE(m$faible_liquidite), logical(1))]
  p2 <- paste0('<section class="page">', entete(t("Le prix : la Côte d’Ivoire face à l’Asie (RAPI-CI)", "Price: Côte d’Ivoire against Asia (RAPI-CI)"), "2/6"),
    sprintf('<h3>%s</h3>', t(sprintf("Prix d’entrée dans l’UE, caoutchouc technique (NC 4001 22 00), %s (%d mois)", per_g, length(dern)),
                             sprintf("EU entry price, technically specified rubber (CN 4001 22 00), %s (%d months)", per_g, length(dern)))),
    nm_svg_lignes(labs, list(ci, as), c("#9A4F12", "#2F6F8F"), c(t("Côte d’Ivoire", "Côte d’Ivoire"), t("Asie", "Asia")), langue),
    sprintf('<h3>%s</h3>', t("Écart Côte d’Ivoire / Asie, en %", "Côte d’Ivoire / Asia gap, in %")),
    nm_svg_barres(labs, dec, langue),
    sprintf('<p class="lecture"><b>%s</b> %s</p>', t("Lecture.", "Reading."), tx("lecture_prix")),
    sprintf('<p class="source">%s</p>', t(
      paste0("Source : Eurostat Comext (valeur en douane CIF, déclarant UE), mise à jour du ", maj, " ; calcul RubberSignal Technologies (", ver$rapi_ci, "). ",
             "Nature : prix et volumes T, écart E. Dernière valeur disponible : ", v$mois_dernier, ". ",
             if (length(rev_p)) paste0("* Mois révisés par Eurostat (mention « révisé ») : ", nm_liste_mois(rev_p, langue), ". ") else "",
             "Sur les 12 derniers mois (", v$periode_12, ") : volume ", v$vol_12m, " t ; écart moyen = moyenne simple (non pondérée) des 12 écarts mensuels ; ",
             "valeur d’un point d’écart = 1 % du composite Asie appliqué à ce volume, soit environ ", v$valeur_point, " (E). ",
             "Mention « faible liquidité » sous 5 000 t dans le mois : ", if (length(fl)) nm_liste_mois(fl, langue) else "aucun mois concerné", "."),
      paste0("Source: Eurostat Comext (CIF customs value, EU reporter), updated ", maj, "; RubberSignal Technologies calculation (", ver$rapi_ci, "). ",
             "Nature: prices and volumes T, gap E. Latest value available: ", v$mois_dernier, ". ",
             if (length(rev_p)) paste0("* Months revised by Eurostat (flagged “revised”): ", nm_liste_mois(rev_p, langue), ". ") else "",
             "Over the last 12 months (", v$periode_12, "): volume ", v$vol_12m, " t; average gap = simple (unweighted) mean of the 12 monthly gaps; ",
             "value of one point of gap = 1% of the Asian composite applied to this volume, about ", v$valeur_point, " (E). ",
             "“Low liquidity” flag below 5,000 t in the month: ", if (length(fl)) nm_liste_mois(fl, langue) else "no month concerned", "."))),
    pied, '</section>')

  # Page 3 : autres origines
  o <- d$t$afrique$origines; deb <- d$t$afrique$debut; fin <- d$t$afrique$fin
  seuil_autres <- d$t$afrique$seuil_liquidite_t %||% 500
  dans <- function(x) Filter(function(m) m$p >= deb && m$p <= fin, x$mois)
  faibles <- unlist(lapply(o, function(x) vapply(Filter(function(m) isTRUE(m$faible_liquidite), dans(x)), function(m)
    sprintf("%s %s (%s t)", nm_apos(if (fr) x$nom_fr else x$nom_en), nm_mois(m$p, langue), nm_num(m$vol_t, 0, langue)), "")))
  rev_af <- unlist(lapply(o, function(x) {
    p <- vapply(Filter(function(m) isTRUE(m$revise), dans(x)), function(m) m$p, "")
    if (length(p)) sprintf("%s%s %s", nm_apos(if (fr) x$nom_fr else x$nom_en), if (fr) " :" else ":", nm_liste_mois(p, langue)) else NULL
  }))
  lignes <- paste(vapply(o, function(x) {
    m <- x$mois[[length(x$mois)]]
    marque <- if (any(vapply(dans(x), function(m) isTRUE(m$faible_liquidite), logical(1)))) "\u00a0†" else ""
    sprintf('<tr><td>%s%s</td><td class="n">%s</td><td class="n">%s</td><td class="n">%s</td><td class="n">%s</td></tr>',
      nm_esc(nm_apos(if (fr) x$nom_fr else x$nom_en)), marque, nm_num(x$vol_tsnr_t, 0, langue), nm_num(x$prix_eur_kg, 2, langue),
      if (isTRUE(x$reference)) t("référence", "benchmark") else nm_pct(x$ecart_ci_pct, 1, langue, TRUE),
      if (isTRUE(x$reference)) t("référence", "benchmark") else nm_pct(m$ecart, 1, langue, TRUE))
  }, ""), collapse = "")
  per <- nm_periode(deb, fin, langue)
  maj_af <- nm_date(d$t$afrique$maj_eurostat %||% d$t$rapi$maj_eurostat, langue)
  p3 <- paste0('<section class="page">', entete(t("Les autres origines africaines (RAPI-Afrique)", "Other African origins (RAPI-Afrique)"), "3/6"),
    sprintf('<table><tr><th>%s</th><th class="n">%s</th><th class="n">%s</th><th class="n">%s</th><th class="n">%s</th></tr>%s</table>',
      t("Origine", "Origin"), t(paste0("Volume TSNR (t), ", per), paste0("TSNR volume (t), ", per)),
      t("Prix moyen rendu UE (€/kg)", "Average EU-delivered price (€/kg)"),
      t("Écart avec la CI, période", "Gap to CI, period"), t(paste("Écart avec la CI,", nm_mois(fin, langue)), paste("Gap to CI,", nm_mois(fin, langue))), lignes),
    sprintf('<p class="lecture">%s</p>', nm_esc(v$phrase_afrique)),
    sprintf('<p class="source">%s</p>', t(
      paste0("TSNR : caoutchouc naturel techniquement spécifié (NC 4001 22 00). Période : ", per, ". ",
             "Part de la Côte d’Ivoire (", v$part_ci, ") calculée sur les ", length(o), " origines africaines suivies (Guinée et Gabon non suivis, méthode §2 bis). ",
             "Mention « faible liquidité » sous ", nm_num(seuil_autres, 0, langue), " t dans le mois (5 000 t pour la Côte d’Ivoire) ; ces mois restent inclus dans les totaux de la période. ",
             if (length(faibles)) paste0("† Faible liquidité dans la période : ", paste(faibles, collapse = " ; "), ". ") else "Aucun mois en faible liquidité dans la période. ",
             if (length(rev_af)) paste0("Mois révisés : ", paste(rev_af, collapse = " ; "), ". ") else "",
             "Source : Eurostat Comext, mise à jour du ", maj_af, " ; calcul RubberSignal Technologies (", ver$rapi_afrique, "). Nature : volumes et prix T, écarts et part E."),
      paste0("TSNR: technically specified natural rubber (CN 4001 22 00). Period: ", per, ". ",
             "Côte d’Ivoire share (", v$part_ci, ") computed over the ", length(o), " African origins tracked (Guinea and Gabon not tracked, method §2a). ",
             "“Low liquidity” flag below ", nm_num(seuil_autres, 0, langue), " t in the month (5,000 t for Côte d’Ivoire); these months remain included in the period totals. ",
             if (length(faibles)) paste0("† Low liquidity in the period: ", paste(faibles, collapse = "; "), ". ") else "No low-liquidity month in the period. ",
             if (length(rev_af)) paste0("Revised months: ", paste(rev_af, collapse = "; "), ". ") else "",
             "Source: Eurostat Comext, updated ", maj_af, "; RubberSignal Technologies calculation (", ver$rapi_afrique, "). Nature: volumes and prices T, gaps and share E."))),
    pied, '</section>')

  # Page 4 : EUDR
  le <- paste(vapply(d$e$bassins, function(b) sprintf(
    '<tr><td>%s</td><td class="n">%s</td><td class="n">%s</td><td class="n">%s</td><td class="n">%s</td><td class="n">%s</td></tr>',
    nm_esc(nm_zone_nom(d, b, langue)), nm_num(b$foret_2020_ha, 0, langue), nm_num(b$perte_apres_2020_foret_ha, 0, langue), nm_pct(b$part_perte_foret_pct, 1, langue),
    nm_num(b$hevea_2024_ha, 0, langue), nm_num(b$hevea_nouveau_sur_foret_2020_ha, 1, langue)), ""), collapse = "")
  img <- nm_image_base64(file.path(d$racine, "site/assets/sat", paste0(zm$id, "_eudr.jpg")))
  nzm <- nm_zone_nom(d, zm, langue)
  p4 <- paste0('<section class="page">', entete(t("Le risque EUDR par zone de production", "EUDR risk by production area"), "4/6"),
    sprintf('<table><tr><th>%s</th><th class="n">%s</th><th class="n">%s</th><th class="n">%s</th><th class="n">%s</th><th class="n">%s</th></tr>%s</table>',
      t("Zone (≈ 28 000 ha)", "Area (≈ 28,000 ha)"), t("Forêt 2020 (ha)", "2020 forest (ha)"), t(paste0("Perdue ", pertes, " (ha)"), paste0("Lost ", pertes, " (ha)")),
      t("Part perdue", "Share lost"), t("Hévéa 2024 (ha)", "Rubber 2024 (ha)"), t("Nouvel hévéa sur forêt 2020 (ha)", "New rubber on 2020 forest (ha)"), le),
    if (!is.null(img)) sprintf('<figure><img src="%s" alt="%s"><figcaption>%s %s</figcaption></figure>', img,
      t(paste("Vue satellite 2016 de la zone de", nzm, "avec couches EUDR"), paste("2016 satellite view of the", nzm, "area with EUDR layers")),
      t(paste0("Zone de ", nzm, " : vert = forêt 2020 ; bleu = hévéa 2024 ; rouge = perte de forêt après 2020 ; jaune = perte hors forêt."),
        paste0(nzm, " area: green = 2020 forest; blue = rubber 2024; red = forest loss after 2020; yellow = loss outside forest.")),
      nm_esc(paste0(t("Image : ", "Image: "), d$e$sources$image, "."))) else "",
    sprintf('<p class="lecture"><b>%s</b> %s</p>', t("Pour votre diligence raisonnée.", "For your due diligence."), tx("lecture_eudr")),
    sprintf('<p class="source">%s</p>', nm_esc(paste0(
      paste(d$e$sources$foret, "·", d$e$sources$pertes, "·", d$e$sources$hevea),
      t(paste0(". Calcul RubberSignal Technologies du ", nm_date(d$e$date_calcul, langue), " (", ver$eudr, "), nature E ; pertes ", pertes, ", hévéa 2020 et 2024."),
        paste0(". RubberSignal Technologies calculation of ", nm_date(d$e$date_calcul, langue), " (", ver$eudr, "), nature E; losses ", pertes, ", rubber 2020 and 2024."))))),
    pied, '</section>')

  # Page 5 : Côte d'Ivoire amont
  fe <- nm_apromac_fenetre(d, date_note)
  st <- c(publie = "ok", non_confirme = "nc", absent = "nd")[fe$statut]
  rup <- nm_apromac_rupture(d); ir <- if (is.na(rup)) NA_integer_ else match(rup, fe$mois)
  apd <- nm_apromac_dernier(d, date_note)
  apx <- nm_apromac(d); pub <- apx[apx$publiable & apx$mois %in% fe$mois, ]
  exc <- pub[pub$confirmation == "exception documentee", ]
  src_pub <- vapply(seq_len(nrow(pub)), function(i) paste0(nm_mois(pub$mois[i], langue), t(" : ", ": "), nm_source_publique(pub$source[i])), "")
  rsd <- nm_rsci_dernier(d, date_note)
  pc <- Filter(function(p) p$code == "CI", d$t$production$pays)[[1]]
  annee_fao <- d$t$production$annee %||% stop("production$annee absent de terminal.json")
  maj_fao <- nm_date(d$t$production$maj_fao, langue)
  lect_rsci <- nm_texte(d, numero, langue, "lecture_rsci", v, obligatoire = FALSE)
  if (is.null(lect_rsci)) message("Note n°", numero, " (", langue, ") : bloc « lecture_rsci » absent de note_mensuelle.csv (lecture obligatoire du RSCI à rédiger).")
  p5 <- paste0('<section class="page">', entete(t("La Côte d’Ivoire en amont", "Côte d’Ivoire upstream"), "5/6"),
    sprintf('<h3>%s</h3>', t(paste0("Prix APROMAC (FCFA/kg), ", nm_periode(fe$mois[1], fe$mois[12], langue)),
                             paste0("APROMAC price (FCFA/kg), ", nm_periode(fe$mois[1], fe$mois[12], langue)))),
    nm_svg_barres(vapply(fe$mois, function(m) nm_mois_court(m, langue), ""), fe$prix, langue, haut = 180, couleur = "#2F6F8F", dec = 0,
                  statut = st, tous_labels = TRUE, rupture = ir,
                  rupture_txt = if (fr) c("← bord champ", "carreau usine →") else c("← farm gate", "factory gate →")),
    sprintf('<p class="source">%s</p>', t(
      paste0(if (any(fe$statut == "non_confirme")) paste0("Non confirmé (une seule source retrouvée, non publié en valeur) : ", nm_liste_mois(fe$mois[fe$statut == "non_confirme"], langue), ". ") else "",
             if (any(fe$statut == "absent")) paste0("Non disponible (n.d.) : ", nm_liste_mois(fe$mois[fe$statut == "absent"], langue), ". ") else "",
             if (!is.null(apd)) paste0("Dernière valeur confirmée : ", nm_mois(apd$mois, langue), ", ", nm_num(apd$prix_fcfa_kg, 0, langue), " FCFA/kg (O, publiée le ", nm_date(apd$date_publication, langue), ").") else "Aucune valeur confirmée."),
      paste0(if (any(fe$statut == "non_confirme")) paste0("Not confirmed (only one source found, value not published): ", nm_liste_mois(fe$mois[fe$statut == "non_confirme"], langue), ". ") else "",
             if (any(fe$statut == "absent")) paste0("Not available (n/a): ", nm_liste_mois(fe$mois[fe$statut == "absent"], langue), ". ") else "",
             if (!is.null(apd)) paste0("Latest confirmed value: ", nm_mois(apd$mois, langue), ", ", nm_num(apd$prix_fcfa_kg, 0, langue), " FCFA/kg (O, published ", nm_date(apd$date_publication, langue), ").") else "No confirmed value."))),
    sprintf('<p class="lecture">%s%s</p>',
      if (!is.null(rsd)) t(
        paste0("Part du prix mondial qui revient au planteur (", ver$rsci, ", nature E) : ", nm_pct(rsd$rsci_pct, 1, langue), " en ", nm_mois(rsd$mois, langue),
               " (prix APROMAC publié le ", nm_date(rsd$date_publication, langue), ", TSR20 Banque mondiale du mois de référence : ", nm_mois(rsd$ref_mois, langue), "), pour une part officielle de ",
               rsd$part_officielle_pct, "\u00a0% du prix de référence net."),
        paste0("Share of the world price reaching the farmer (", ver$rsci, ", nature E): ", nm_pct(rsd$rsci_pct, 1, langue), " in ", nm_mois(rsd$mois, langue),
               " (APROMAC price published ", nm_date(rsd$date_publication, langue), ", World Bank TSR20 for ", nm_mois(rsd$ref_mois, langue), "), against an official share of ",
               rsd$part_officielle_pct, "% of the net reference price.")) else t("RSCI : aucun mois avec un prix APROMAC confirmé.", "RSCI: no month with a confirmed APROMAC price."),
      if (!is.null(lect_rsci)) paste0(" ", nm_esc(lect_rsci)) else ""),
    sprintf('<p class="lecture">%s</p>', t(
      paste0("Production ", annee_fao, " de la Côte d’Ivoire : ", nm_num(pc$prod_t / 1e6, 2, langue), "\u00a0Mt (", nm_pct(pc$part_monde_pct, 1, langue), " du monde, ",
             nm_pct(pc$part_afrique_pct, 0, langue), " de l’Afrique). FAOSTAT, nature ", pc$nature %||% "–", ", mise à jour du ", maj_fao, " (", ver$faostat, ")."),
      paste0("Côte d’Ivoire ", annee_fao, " production: ", nm_num(pc$prod_t / 1e6, 2, langue), " Mt (", nm_pct(pc$part_monde_pct, 1, langue), " of the world, ",
             nm_pct(pc$part_afrique_pct, 0, langue), " of Africa). FAOSTAT, nature ", pc$nature %||% "–", ", updated ", maj_fao, " (", ver$faostat, ")."))),
    sprintf('<p class="source">%s</p>', t(
      paste0("Prix APROMAC (nature O) : prix officiel du mois relayé par la presse ivoirienne. Un mois n’est publié en valeur que s’il est confirmé par deux sources indépendantes",
             if (nrow(exc)) paste0(" ; exception documentée : ", paste(vapply(seq_len(nrow(exc)), function(i) paste0(nm_mois(exc$mois[i], langue), " (source unique)"), ""), collapse = ", ")) else "",
             ". Sources des mois publiés : ", if (length(src_pub)) paste(src_pub, collapse = " ; ") else "aucune", ". ",
             if (!is.na(rup)) paste0("Rupture de série en ", nm_mois(rup, langue), " (trait pointillé) : prix bord champ avant, prix carreau usine depuis la réforme du 1er mai 2026 ; les deux ne se comparent pas directement.") else ""),
      paste0("APROMAC price (nature O): official monthly price reported by the Ivorian press. A month is published as a value only if confirmed by two independent sources",
             if (nrow(exc)) paste0("; documented exception: ", paste(vapply(seq_len(nrow(exc)), function(i) paste0(nm_mois(exc$mois[i], langue), " (single source)"), ""), collapse = ", ")) else "",
             ". Sources of published months: ", if (length(src_pub)) paste(src_pub, collapse = "; ") else "none", ". ",
             if (!is.na(rup)) paste0("Series break in ", nm_mois(rup, langue), " (dotted line): farm-gate price before, factory-gate price since the 1 May 2026 reform; the two do not compare directly.") else ""))),
    pied, '</section>')

  # Page 6 : méthode
  p6 <- paste0('<section class="page">', entete(t("EUDR ce mois-ci", "EUDR this month"), "6/6"),
    nm_veille(d, langue, date_note),
    sprintf('<h2 class="sous-titre">%s</h2>', t("Méthode et avertissements", "Method and disclaimers")),
    '<ul class="methode">',
    sprintf('<li>%s</li>', t("<b>Sources ouvertes seulement</b> : Eurostat Comext, FAOSTAT, JRC, Hansen (UMD), Forest Data Partnership, EOxCloudless 2016 (CC BY 4.0), Banque mondiale, BCE, APROMAC (presse ivoirienne). Aucune cotation sous licence n’est reproduite.",
                              "<b>Open sources only</b>: Eurostat Comext, FAOSTAT, JRC, Hansen (UMD), Forest Data Partnership, EOxCloudless 2016 (CC BY 4.0), World Bank, ECB, APROMAC (Ivorian press). No licensed quote is reproduced.")),
    sprintf('<li>%s</li>', t("<b>Nature de chaque valeur</b> (méthode §1) : T = transaction (valeur et quantité déclarées en douane) ; O = publication officielle (APROMAC, FAO) ; D = déclaration d’un panel (aucune dans cette note) ; E = estimation calculée (écarts, part, RSCI, indicateur EUDR) ; J = jugement de l’évaluateur (aucun dans cette note).",
                              "<b>Nature of each value</b> (method §1): T = transaction (value and quantity declared at customs); O = official publication (APROMAC, FAO); D = panel declaration (none in this note); E = calculated estimate (gaps, share, RSCI, EUDR indicator); J = assessor judgement (none in this note).")),
    sprintf('<li>%s</li>', t(paste0("<b>Méthodes publiques et versionnées</b> (", NM_VERSION, " au journal des versions), inspirées des principes IOSCO pour les indices de référence : rubbersignal.com/methode.html."),
                              paste0("<b>Public, versioned methods</b> (", NM_VERSION, " in the version log), inspired by the IOSCO principles for benchmarks: rubbersignal.com/methode.html."))),
    sprintf('<li>%s</li>', t("<b>Indépendance</b> : ni intérêt dans le négoce ni dans les plantations. Les données confiées par un client n’alimentent aucun indice.",
                              "<b>Independence</b>: no interest in trading or plantations. Data shared by a client feeds no index.")),
    sprintf('<li>%s</li>', t("<b>Ce que cette note n’est pas</b> : ni un conseil d’investissement, ni une certification de conformité EUDR, ni une désignation d’acteur.",
                              "<b>What this note is not</b>: neither investment advice, nor an EUDR compliance certification, nor a designation of any actor.")),
    sprintf('<li>%s</li>', t("<b>Données de la note</b> : fournies dans le fichier Excel joint.", "<b>Data in this note</b>: provided in the attached Excel file.")),
    '</ul>',
    sprintf('<p class="contact">%s</p>', t("Questions, remarques, corrections : <b>contact@rubbersignal.com</b>", "Questions, comments, corrections: <b>contact@rubbersignal.com</b>")),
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
  .chiffres { display: flex; gap: 6mm; margin: 4mm 0 3mm; }
  .chiffres div { flex: 1; border-top: 2px solid #9A4F12; padding-top: 2mm; }
  .chiffres b { display: block; font-size: 22pt; color: #14261F; }
  .chiffres span { display: block; font-size: 9pt; color: #5B6660; }
  .chiffres small.fiche { display: block; font-size: 7.5pt; color: #6B746F; margin-top: 1mm; }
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
  figure { margin: 3mm 0; } figure img { width: 100%; max-height: 90mm; object-fit: cover; }
  figcaption { font-size: 8pt; color: #5B6660; }
  .src { color: #6B746F; font-size: 8.5pt; }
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
# Chaque feuille est décrite dans « Fiches » : période, unité, nature, source, date de source, version.
nm_excel_feuilles <- function(d, numero = 0, date_note = Sys.Date()) {
  v <- nm_valeurs(d, "fr", date_note)
  vm <- d$t$meta$versions_methode
  r <- d$t$rapi$mois; n <- length(r); maj <- d$t$rapi$maj_eurostat
  rapi <- data.frame(mois = vapply(r, function(m) m$p, ""), volume_t = vapply(r, function(m) m$vol_t, 0),
                     ci_eur_kg = vapply(r, function(m) m$ci_eur, 0), asie_eur_kg = vapply(r, function(m) m$asie_eur, 0),
                     ecart_pct = vapply(r, function(m) m$decote, 0),
                     revise = vapply(r, function(m) isTRUE(m$revise), FALSE),
                     faible_liquidite = vapply(r, function(m) isTRUE(m$faible_liquidite), FALSE), stringsAsFactors = FALSE)
  o <- d$t$afrique$origines; deb <- d$t$afrique$debut; fin <- d$t$afrique$fin
  afr <- do.call(rbind, lapply(o, function(x) {
    m <- x$mois[[length(x$mois)]]
    data.frame(origine = x$nom_fr, periode = paste(deb, "a", fin), volume_tsnr_t = x$vol_tsnr_t, prix_eur_kg = x$prix_eur_kg,
               ecart_ci_periode_pct = if (isTRUE(x$reference)) NA_real_ else x$ecart_ci_pct,
               mois_dernier = m$p, ecart_ci_mois_dernier_pct = if (isTRUE(x$reference)) NA_real_ else m$ecart, stringsAsFactors = FALSE)
  }))
  afm <- do.call(rbind, lapply(o, function(x) do.call(rbind, lapply(x$mois, function(m) data.frame(
    origine = x$nom_fr, mois = m$p, volume_t = m$vol_t, prix_eur_kg = m$eur %||% m$ci_eur %||% NA_real_,
    ecart_ci_pct = if (isTRUE(x$reference)) NA_real_ else (m$ecart %||% NA_real_),
    faible_liquidite = isTRUE(m$faible_liquidite), revise = isTRUE(m$revise),
    dans_periode_note = m$p >= deb && m$p <= fin, stringsAsFactors = FALSE)))))
  r12 <- r[max(1, n - 11):n]
  derivees <- data.frame(
    indicateur = c("Valeur d'un point d'ecart", "Part de la Cote d'Ivoire", "Ecart moyen CI / Asie sur 12 mois"),
    valeur = c(round(sum(vapply(r12, function(m) m$vol_t * 1000 * m$asie_eur, 0)) / 100 / 1e6, 2),
               round(100 * o[[which(vapply(o, function(x) x$code == "CI", FALSE))]]$vol_tsnr_t / sum(vapply(o, function(x) x$vol_tsnr_t, 0)), 1),
               round(mean(vapply(r12, function(m) m$decote, 0)), 2)),
    unite = c("M EUR par an", "% du volume TSNR", "%"),
    periode = c(paste(r12[[1]]$p, "a", r12[[length(r12)]]$p), paste(deb, "a", fin), paste(r12[[1]]$p, "a", r12[[length(r12)]]$p)),
    definition = c("Somme(volume x composite Asie) / 100 sur 12 mois : 1 % du prix Asie applique au volume ivoirien",
                   paste0("Volume TSNR CI / volume TSNR des ", length(o), " origines africaines suivies (Guinee et Gabon non suivis)"),
                   "Moyenne simple (non ponderee) des 12 ecarts mensuels"),
    nature = "E", version = NM_VERSION, stringsAsFactors = FALSE)
  eudr <- do.call(rbind, lapply(d$e$bassins, function(b) data.frame(zone = nm_zone_nom(d, b, "fr"), surface_ha = b$surface_ha, foret_2020_ha = b$foret_2020_ha,
                                perte_apres_2020_foret_ha = b$perte_apres_2020_foret_ha, part_perdue_pct = b$part_perte_foret_pct,
                                hevea_2020_ha = b$hevea_2020_ha, hevea_2024_ha = b$hevea_2024_ha,
                                nouvel_hevea_sur_foret_2020_ha = b$hevea_nouveau_sur_foret_2020_ha, stringsAsFactors = FALSE)))
  fe <- nm_apromac_fenetre(d, date_note); apx <- nm_apromac(d)
  i <- match(fe$mois, apx$mois); pub <- fe$statut == "publie"
  ap <- data.frame(mois = fe$mois,
                   statut = c(publie = "publie", non_confirme = "non confirme (une seule source) : valeur non publiee", absent = "absent (n.d.)")[fe$statut],
                   confirmation = ifelse(pub, apx$confirmation[i], NA_character_),
                   prix_fcfa_kg = fe$prix, type = ifelse(pub, apx$type[i], NA_character_),
                   source = ifelse(pub, nm_source_publique(apx$source[i]), NA_character_),
                   url = ifelse(pub, apx$url[i], NA_character_), date_publication = ifelse(pub, apx$date_publication[i], NA_character_),
                   stringsAsFactors = FALSE, row.names = NULL)
  ok <- apx$mois[apx$publiable]
  rs <- Filter(function(x) x$mois %in% ok, d$t$rsci$historique)
  rsci <- if (length(rs)) do.call(rbind, lapply(rs, function(x) data.frame(mois = x$mois, apromac_fcfa_kg = x$apromac_fcfa, date_publication_apromac = x$date_publication %||% NA_character_,
                                    mois_reference = x$ref_mois, tsr20_bm_usd_kg = x$tsr20_ref %||% NA_real_, taux_usd_eur = x$taux_usd_eur %||% NA_real_,
                                    rsci_pct = x$rsci_pct, part_officielle_pct = x$part_officielle_pct, stringsAsFactors = FALSE)))
          else data.frame(mois = character(), rsci_pct = numeric())
  pc <- Filter(function(p) p$code == "CI", d$t$production$pays)[[1]]
  fao <- data.frame(pays = pc$nom_fr, annee = d$t$production$annee, production_t = pc$prod_t, part_monde_pct = pc$part_monde_pct,
                    part_afrique_pct = pc$part_afrique_pct, nature = pc$nature %||% NA_character_, maj_fao = d$t$production$maj_fao,
                    licence = d$t$production$licence %||% "FAOSTAT, CC BY 4.0", stringsAsFactors = FALSE)
  maj_af <- d$t$afrique$maj_eurostat %||% maj
  manq <- fe$mois[fe$statut != "publie"]
  fiches <- data.frame(
    feuille = c("RAPI_CI", "RAPI_Afrique", "Afrique_mensuel", "Valeurs_derivees", "EUDR", "APROMAC", "RSCI", "FAOSTAT"),
    periode = c(paste(r[[1]]$p, "a", r[[n]]$p), paste(deb, "a", fin), paste(afm$mois[1], "a", max(afm$mois)), "voir la feuille",
                paste("foret 2020 ; pertes", nm_annees_pertes(d), "; hevea 2020 et 2024"), paste(fe$mois[1], "a", fe$mois[12]),
                if (nrow(rsci)) paste(rsci$mois[1], "a", rsci$mois[nrow(rsci)]) else "aucun mois", d$t$production$annee),
    unite = c("t ; EUR/kg ; %", "t ; EUR/kg ; %", "t ; EUR/kg ; %", "voir la feuille", "ha ; %", "FCFA/kg", "% ; FCFA/kg ; USD/kg", "t ; %"),
    nature = c("T (volumes, prix) ; E (ecart)", "T (volumes, prix) ; E (ecarts)", "T (volumes, prix) ; E (ecart)", "E", "E", "O", "E (RSCI) ; O (APROMAC)", pc$nature %||% "O"),
    source = c("Eurostat Comext DS-045409, NC 4001 22 00", "Eurostat Comext DS-045409, NC 4001 22 00", "Eurostat Comext DS-045409, NC 4001 22 00",
               "Calcul RubberSignal Technologies", paste(d$e$sources$foret, d$e$sources$pertes, d$e$sources$hevea, sep = " | "),
               "APROMAC, prix officiel relaye par la presse ivoirienne (2 sources independantes, sauf exception documentee)",
               "APROMAC ; Banque mondiale Pink Sheet (TSR20) ; BCE", "FAOSTAT, produit 836"),
    date_source = c(maj, maj_af, maj_af, maj, d$e$date_calcul, "voir date_publication", "voir date_publication_apromac", d$t$production$maj_fao),
    version = c(vm$rapi_ci %||% d$t$rapi$version, vm$rapi_afrique %||% d$t$afrique$version, vm$rapi_afrique %||% d$t$afrique$version, NM_VERSION,
                d$e$version, vm$apromac %||% NM_VERSION, vm$rsci %||% d$t$rsci$version, vm$faostat %||% d$t$production$version),
    stringsAsFactors = FALSE)
  lisez <- data.frame(information = c(
    paste0("RubberSignal Technologies, note mensuelle n ", numero, " du ", format(as.Date(date_note), "%d/%m/%Y"), " : donnees de la note (", NM_VERSION, ")"),
    paste0("Statut : ", if (nm_publiable(d, numero)) "validee par l'evaluateur" else "PROJET, en attente de validation : ne pas diffuser"),
    "Feuille Fiches : periode, unite, nature, source, date de source et version de chaque feuille",
    "Nature (methode.html, section 1) : T = transaction en douane ; O = publication officielle ; D = declaration ; E = estimation calculee ; J = jugement de l'evaluateur",
    paste0("Mois APROMAC non publies en valeur (", fe$mois[1], " a ", fe$mois[12], ") : ",
           if (length(manq)) paste(paste0(manq, " (", ifelse(fe$statut[fe$statut != "publie"] == "absent", "absent", "non confirme"), ")"), collapse = ", ") else "aucun"),
    "RSCI : la part officielle s'applique a un prix de reference net non publie ; l'ecart entre le RSCI et la part officielle ne mesure pas un non-respect",
    "Licences : series ouvertes uniquement ; aucune cotation sous licence",
    "Contact : contact@rubbersignal.com"), stringsAsFactors = FALSE)
  list(Lisez_moi = lisez, Fiches = fiches, RAPI_CI = rapi, RAPI_Afrique = afr, Afrique_mensuel = afm, Valeurs_derivees = derivees,
       EUDR = eudr, APROMAC = ap, RSCI = rsci, FAOSTAT = fao)
}
nm_excel <- function(d, chemin, numero = 0, date_note = Sys.Date()) {
  if (!requireNamespace("openxlsx", quietly = TRUE)) { message("openxlsx absent : annexe Excel non produite"); return(invisible(FALSE)) }
  openxlsx::write.xlsx(nm_excel_feuilles(d, numero, date_note), chemin, overwrite = TRUE)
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

# ---- Génération ------------------------------------------------------------
# Garde-fou : site/notes/n<numero> seulement si la note est publiable (textes et veille
# « valide » + ligne au registre des validations). Sinon tout va dans
# output/notes/n<numero>_projet (non suivi) et une version publiée est retirée du site.
nm_generer <- function(numero = 0L, racine = ".", pdf = FALSE, date_note = Sys.Date()) {
  d <- nm_charger(racine)
  publiable <- nm_publiable(d, numero)
  dir_out <- file.path(racine, "output/notes")
  web_public <- file.path(racine, "site/notes", paste0("n", numero))
  retrait <- NA_character_
  if (publiable) {
    dir_web <- web_public; dir_docs <- dir_out
  } else {
    dir_web <- file.path(dir_out, paste0("n", numero, "_projet")); dir_docs <- dir_web
    if (dir.exists(web_public)) {                       # retrait du site public : déplacé, jamais effacé
      retrait <- file.path(dir_out, "retraits", paste0("n", numero, "_", format(Sys.time(), "%Y%m%d_%H%M%S")))
      dir.create(dirname(retrait), recursive = TRUE, showWarnings = FALSE)
      if (!file.rename(web_public, retrait)) stop("impossible de retirer ", web_public, " du site public")
      message("RETRAIT : ", web_public, " n'est plus publiable ; déplacé vers ", retrait)
    }
  }
  dir.create(dir_web, recursive = TRUE, showWarnings = FALSE); dir.create(dir_docs, recursive = TRUE, showWarnings = FALSE)
  ecrits <- character()
  for (lg in c("fr", "en")) {
    h <- nm_html(d, numero, lg, date_note)
    f <- file.path(dir_web, paste0(lg, ".html"))
    con <- file(f, open = "wb"); writeBin(charToRaw(enc2utf8(h)), con); close(con)
    ecrits <- c(ecrits, f)
    if (pdf) {
      p <- file.path(dir_docs, sprintf("RubberSignal_note_n%d_%s.pdf", numero, lg))
      if (nm_pdf(f, p)) ecrits <- c(ecrits, p)
    }
  }
  x <- file.path(dir_docs, sprintf("RubberSignal_note_n%d_donnees.xlsx", numero))
  if (nm_excel(d, x, numero, date_note)) ecrits <- c(ecrits, x)
  invisible(list(publiable = publiable, dir_web = dir_web, dir_docs = dir_docs, ecrits = ecrits, retrait = retrait,
                 statut_textes = nm_statut_valide(d, numero), validation = nm_validation_note(d, numero)))
}

if (sys.nframe() == 0) {
  args <- commandArgs(trailingOnly = TRUE)
  numero <- suppressWarnings(as.integer(args[!startsWith(args, "--")][1])); if (is.na(numero)) numero <- 0L
  g <- nm_generer(numero, ".", pdf = "--pdf" %in% args)
  for (f in g$ecrits) cat("Écrit :", f, "\n")
  cat("Textes et veille :", if (g$statut_textes) "valide" else "projet", "\n")
  cat("Registre des validations :", if (is.null(g$validation)) "aucune ligne pour cette note" else paste(g$validation$decision, "le", g$validation$date), "\n")
  cat("Statut de la note :", if (g$publiable) "PUBLIABLE (site/notes)" else "PROJET (bandeau affiché, dossier non publié, ne pas diffuser)", "\n")
}
