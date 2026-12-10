# =============================================================
# RUBBERSIGNAL.COM — Script 00 : Regles metier (fonctions pures)
# Version : 1.0 (novembre 2026)
# Role    : regles partagees par les scripts 01, 03, 04 et les tests.
#           Aucune lecture reseau ici : tout est testable hors ligne.
#   1. Fraicheur d'une valeur (14 jours hebdo, 45 jours mensuel)
#   2. Conversion FRED PRUBBUSDM (US cents/lb -> USD/kg)
#   3. Mecanisme officiel CHPH/CHPC : part planteur selon la date
#   4. Calcul du RSCI
#   5. Prix APROMAC : fusion saisie manuelle + historique presse
#   6. Affichage (mois, dates)
#   7. IOSCO : nature T/O/D/E/J et version de methode       (v1.1, mission 2)
#   8. Licence : registre des series + RS_PUBLIER_SOURCES_SOUS_LICENCE
#   9. Pre-RSI : sens, poids, renormalisation, seuil de 3 composantes
#      (9 bis : lecture des taux de change sans valeur de secours)
#  10. Volatilite historique (Monte Carlo, fourchette sans derive)
#  11. RAPI-CI v1 : douanes UE (Eurostat Comext), prix CIF, composite Asie,
#      decote CI, drapeaux, phrase de lecture                (mission 3)
# Usage   : source("scripts/00_regles.R")
# =============================================================

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || (length(a) == 1 && is.na(a))) b else a

# Format commun d'une valeur publiee (principe 3 du batisseur)
rs_valeur <- function(valeur, unite, source, date_source, methode, ...) {
  c(list(valeur = valeur, unite = unite, source = source,
         date_source = if (is.null(date_source) || is.na(date_source)) NA_character_
                       else as.character(date_source),
         methode = methode), list(...))
}


# ── 1. FRAICHEUR ─────────────────────────────────────────────
# statut : "frais"         age entre 0 et max_jours
#          "perime"        age > max_jours  -> jamais presente comme prix actuel
#          "date_inconnue" pas de date de source -> traite comme non frais
#          "date_future"   date posterieure a la reference (incoherent)

RS_MAX_JOURS_HEBDO   <- 14
RS_MAX_JOURS_MENSUEL <- 45

rs_fraicheur <- function(date_source, date_ref = Sys.Date(), max_jours = RS_MAX_JOURS_HEBDO) {
  d <- suppressWarnings(as.Date(date_source %||% NA_character_))
  if (length(d) != 1 || is.na(d))
    return(list(statut = "date_inconnue", age_jours = NA_real_, max_jours = max_jours))
  age <- as.numeric(as.Date(date_ref) - d)
  statut <- if (age < 0) "date_future" else if (age > max_jours) "perime" else "frais"
  list(statut = statut, age_jours = age, max_jours = max_jours)
}

rs_est_frais <- function(date_source, date_ref = Sys.Date(), max_jours = RS_MAX_JOURS_HEBDO)
  identical(rs_fraicheur(date_source, date_ref, max_jours)$statut, "frais")


# ── 2. CONVERSIONS ───────────────────────────────────────────

RS_LB_PAR_KG <- 2.20462

# FRED PRUBBUSDM (FMI, "Global price of Rubber") : U.S. cents per pound
rs_cents_lb_vers_usd_kg <- function(x) x * RS_LB_PAR_KG / 100


# ── 3. MECANISME OFFICIEL (part planteur) ────────────────────
# Parametre reglementaire (pas une donnee de marche) : historique date.
# date_effet NA = regime anterieur, date de debut non documentee.

RS_MECANISME_CHPH <- data.frame(
  date_effet        = as.Date(c(NA, "2022-05-01", "2026-05-01")),
  part_planteur_pct = c(61, 63, 66),
  reference = c(
    "Regime anterieur a mai 2022 : 61 % (date de debut non documentee)",
    "Decision provisoire CHPH n.0037 (mai 2022) : 63 % planteurs / 37 % transformateurs",
    paste("Accord interprofessionnel du 16/02/2026, enterine par le CHPC le 29/04/2026 :",
          "66 % du prix de reference net, decote de 2 FCFA/kg supprimee,",
          "reference SGX-SICOM TSR20 du mois precedent, prix APROMAC = prix carreau usine,",
          "marge intermediaire plafonnee a 20 FCFA/kg")
  ),
  url = c(
    NA_character_,
    NA_character_,
    paste("https://www.ecofinagency.com/news-agriculture/2606-56831-ivory-coast-raises-natural-rubber-growers-share-of-reference-price-for-2026",
          "https://www.sikafinance.com/marches/cote-d-ivoire-fin-de-la-decote-et-meilleure-remuneration-des-planteurs-la-campagne-heveicole-2026-demarre-sous-de-bons-auspices_62460")
  ),
  stringsAsFactors = FALSE
)

# DRC de reference : 60 %, A CONFIRMER apres la reforme 2026 (texte de
# l'accord du 16/02/2026 non encore verifie sur ce point).
RS_DRC_REFERENCE        <- 0.60
RS_DRC_STATUT           <- "a confirmer apres reforme 2026"

# Taux en vigueur a une date (ex. premier jour du mois du prix APROMAC)
rs_taux_planteur <- function(date, table = RS_MECANISME_CHPH) {
  d <- as.Date(date)
  if (is.na(d)) stop("rs_taux_planteur : date manquante")
  ok <- is.na(table$date_effet) | table$date_effet <= d
  if (!any(ok)) stop("rs_taux_planteur : aucun regime en vigueur au ", d)
  i <- max(which(ok))
  list(part_planteur_pct = table$part_planteur_pct[i],
       date_effet = if (is.na(table$date_effet[i])) NA_character_ else as.character(table$date_effet[i]),
       reference = table$reference[i], url = table$url[i])
}

# "2026-09" -> as.Date("2026-09-01")
rs_mois_vers_date <- function(mois) as.Date(paste0(substr(mois, 1, 7), "-01"))

# Mois precedent : "2026-05" -> "2026-04"
rs_mois_precedent <- function(mois) {
  d <- rs_mois_vers_date(mois)
  format(seq(d, by = "-1 month", length.out = 2)[2], "%Y-%m")
}


# ── 4. RSCI ──────────────────────────────────────────────────
# RSCI = (prix APROMAC en USD / DRC) / prix de reference TSR20 (USD/kg) x 100
# Le taux officiel compare est celui en vigueur au mois du prix APROMAC.

rs_calcul_rsci <- function(prix_fcfa_kg, fcfa_par_usd, ref_usd_kg, mois_prix,
                           drc = RS_DRC_REFERENCE) {
  taux <- rs_taux_planteur(rs_mois_vers_date(mois_prix))
  if (!all(is.finite(c(prix_fcfa_kg, fcfa_par_usd, ref_usd_kg, drc))) || ref_usd_kg <= 0)
    return(list(prix_usd = NA_real_, prix_planteur_sec_usd = NA_real_, rsci_pct = NA_real_,
                ecart_pts = NA_real_, taux = taux))
  prix_usd <- round(prix_fcfa_kg / fcfa_par_usd, 4)
  sec      <- round(prix_usd / drc, 4)
  rsci     <- round(sec / ref_usd_kg * 100, 1)
  list(prix_usd = prix_usd, prix_planteur_sec_usd = sec, rsci_pct = rsci,
       ecart_pts = round(rsci - taux$part_planteur_pct, 1), taux = taux)
}


# ── 5. PRIX APROMAC ──────────────────────────────────────────
# Saisie manuelle datee : data/reference/prix_apromac.csv
#   mois, prix_fcfa_kg, type, source, url, date_publication
# Historique presse automatique (script 00_sources) : data/reference/apromac_history.csv
#   mois, prix_fcfa, source, url, date_ajout
# Regle : la saisie manuelle prime ; un desaccord est signale.

rs_apromac_manuel_lire <- function(f = "data/reference/prix_apromac.csv") {
  if (!file.exists(f)) stop("APROMAC : fichier de saisie introuvable : ", f)
  m <- utils::read.csv(f, stringsAsFactors = FALSE, colClasses = "character", encoding = "UTF-8")
  attendues <- c("mois", "prix_fcfa_kg", "type", "source", "url", "date_publication")
  manque <- setdiff(attendues, names(m))
  if (length(manque) > 0) stop("APROMAC : colonnes manquantes dans ", f, " : ", paste(manque, collapse = ", "))
  m$prix_fcfa_kg <- suppressWarnings(as.numeric(m$prix_fcfa_kg))
  bad <- !grepl("^[0-9]{4}-[0-9]{2}$", m$mois) | !is.finite(m$prix_fcfa_kg)
  if (any(bad)) stop("APROMAC : ligne(s) invalide(s) dans ", f, " : ", paste(which(bad), collapse = ", "))
  m
}

rs_apromac_fusion <- function(manuel, auto = NULL) {
  out <- data.frame(mois = manuel$mois, prix_fcfa = manuel$prix_fcfa_kg,
                    type = manuel$type, source = manuel$source, url = manuel$url,
                    date_publication = manuel$date_publication, date_releve_presse = NA_character_, origine = "saisie",
                    stringsAsFactors = FALSE)
  alertes <- character()
  if (!is.null(auto) && nrow(auto) > 0) {
    for (i in seq_len(nrow(auto))) {
      a <- auto[i, ]
      if (a$mois %in% out$mois) {
        v <- out$prix_fcfa[out$mois == a$mois][1]
        if (!isTRUE(all.equal(as.numeric(a$prix_fcfa), v)))
          alertes <- c(alertes, sprintf("APROMAC %s : saisie %s FCFA, presse %s FCFA (saisie retenue)",
                                        a$mois, v, a$prix_fcfa))
      } else {
        out <- rbind(out, data.frame(mois = a$mois, prix_fcfa = as.numeric(a$prix_fcfa),
                                     type = "type non précisé par la source", source = a$source, url = a$url,
                                     date_publication = NA_character_,
                                     date_releve_presse = as.character(a$date_ajout %||% NA_character_),
                                     origine = "presse_auto",
                                     stringsAsFactors = FALSE))
      }
    }
  }
  out <- out[order(out$mois), , drop = FALSE]
  rownames(out) <- NULL
  list(historique = out, alertes = alertes)
}

# Dernier mois disponible <= mois de la date de collecte + alerte si le mois en cours manque
rs_apromac_dernier <- function(h, aujourdhui = Sys.Date()) {
  cur <- format(as.Date(aujourdhui), "%Y-%m")
  h   <- h[h$mois <= cur, , drop = FALSE]
  if (nrow(h) == 0) stop("APROMAC : aucun prix pour le mois courant ou avant.")
  r   <- h[order(h$mois, decreasing = TRUE)[1], , drop = FALSE]
  age <- (as.integer(substr(cur, 1, 4)) - as.integer(substr(r$mois, 1, 4))) * 12 +
         (as.integer(substr(cur, 6, 7)) - as.integer(substr(r$mois, 6, 7)))
  alerte <- if (age == 0) NA_character_ else
    sprintf("APROMAC : prix de %s absent du fichier de saisie ; dernier mois disponible %s (%s FCFA/kg, %d mois de retard)",
            cur, r$mois, r$prix_fcfa, age)
  c(as.list(r), list(age_mois = age, mois_courant = cur, mois_courant_manquant = age > 0,
                     alerte = alerte))
}

# ── 5 bis. PRIX APROMAC : CONFIRMATION ET MENTION PUBLIQUE ────
# Règle de publication (10/12/2026, la même que la note mensuelle) : un mois
# APROMAC n'est publié en valeur (prix ET RSCI) que si la colonne « confirmation »
# de data/reference/prix_apromac.csv vaut « 2 sources » ou « exception documentee ».
# Sinon il apparaît « non confirmé », sans chiffre. Un mois venu seulement de la
# presse automatique (absent du fichier de saisie) est « non confirme ».
# UN SEUL RÉGLAGE : FALSE republierait tous les mois saisis (décision de l'évaluateur).
RS_RSCI_EXIGE_CONFIRMATION <- TRUE
RS_APROMAC_CONFIRMATIONS <- c("2 sources", "exception documentee", "non confirme")
RS_APROMAC_CONFIRMATIONS_PUBLIABLES <- c("2 sources", "exception documentee")

# Fichier de saisie + colonne « confirmation » obligatoire et contrôlée (arrêt sinon)
rs_apromac_confirmations_lire <- function(f = "data/reference/prix_apromac.csv") {
  m <- rs_apromac_manuel_lire(f)
  if (!"confirmation" %in% names(m))
    stop("APROMAC : colonne « confirmation » absente de ", f, " (2 sources / exception documentee / non confirme)")
  bad <- !m$confirmation %in% RS_APROMAC_CONFIRMATIONS
  if (any(bad)) stop("APROMAC : confirmation inconnue dans ", f, ", ligne(s) ", paste(which(bad), collapse = ", "))
  if (anyDuplicated(m$mois)) stop("APROMAC : mois en double dans ", f, " : ", paste(unique(m$mois[duplicated(m$mois)]), collapse = ", "))
  m
}

rs_apromac_publiable <- function(confirmation, exige = RS_RSCI_EXIGE_CONFIRMATION) {
  if (isFALSE(exige)) return(rep(TRUE, length(confirmation)))
  !is.na(confirmation) & confirmation %in% RS_APROMAC_CONFIRMATIONS_PUBLIABLES
}

rs_apromac_confirmation_libelle <- function(confirmation, langue = "fr") {
  fr <- c("2 sources" = "2 sources", "exception documentee" = "exception documentée", "non confirme" = "non confirmé")
  en <- c("2 sources" = "2 sources", "exception documentee" = "documented exception", "non confirme" = "not confirmed")
  l <- if (langue == "fr") fr else en
  out <- unname(l[confirmation]); out[is.na(out)] <- l[["non confirme"]]; out
}

# Type de prix lisible : « a confirmer » (saisie interne) devient « type non précisé »
rs_apromac_type_public <- function(type) {
  type <- ifelse(is.na(type), "", type)
  ifelse(grepl("confirmer", type, ignore.case = TRUE), "type non précisé", type)
}

# Mention publique d'une source APROMAC, tirée de la colonne « source » SANS la
# modifier : nom du média ou de l'organisme (avant la première virgule, sans les
# parenthèses ni les commentaires internes), seconde source citée (« confirme par
# X »), date de publication, lien https. Vectorisée.
rs_apromac_source_publique <- function(source, url = NA_character_, date_publication = NA_character_) {
  n <- length(source)
  source <- ifelse(is.na(source), "", source)
  url <- rep_len(as.character(url), n); date_publication <- rep_len(as.character(date_publication), n)
  s <- gsub("\\s*\\([^()]*\\)", "", source)                 # parenthèses : commentaires ou détails internes
  s <- sub("\\s+-\\s+.*$", "", s)                            # « - a confirmer APROMAC »
  media <- trimws(sub(",.*$", "", s))
  media[!nzchar(media)] <- "source non précisée"
  conf <- ifelse(grepl("confirm[eé] par ", source, ignore.case = TRUE),
                 trimws(sub("^.*confirm[eé] par ([^();]+).*$", "\\1", source, ignore.case = TRUE)), NA_character_)
  dp <- ifelse(is.na(date_publication) | !nzchar(date_publication), NA_character_, date_publication)
  d <- suppressWarnings(as.Date(dp, optional = TRUE))
  data.frame(media = media, confirmee_par = conf,
             date = ifelse(is.na(d), NA_character_, format(d, "%Y-%m-%d")),
             url = ifelse(!is.na(url) & grepl("^https://", url), url, NA_character_),
             mention = paste0(media, ifelse(is.na(d), "", paste0(", ", format(d, "%d/%m/%Y")))),
             stringsAsFactors = FALSE)
}


# ── 6. AFFICHAGE ─────────────────────────────────────────────

RS_MOIS_LONG_FR <- c("janvier", "fevrier", "mars", "avril", "mai", "juin", "juillet",
                     "aout", "septembre", "octobre", "novembre", "decembre")
RS_MOIS_LONG_FR_ACC <- c("janvier", "février", "mars", "avril", "mai", "juin", "juillet",
                         "août", "septembre", "octobre", "novembre", "décembre")
RS_MOIS_LONG_EN <- month.name

rs_mois_libelle <- function(mois, langue = "fr") {
  if (is.null(mois) || is.na(mois) || !nzchar(mois)) return("mois inconnu")
  i <- as.integer(substr(mois, 6, 7)); a <- substr(mois, 1, 4)
  if (langue == "fr") paste(RS_MOIS_LONG_FR_ACC[i], a) else paste(RS_MOIS_LONG_EN[i], a)
}

rs_date_fr <- function(d) if (is.null(d) || is.na(d)) "date inconnue" else format(as.Date(d), "%d/%m/%Y")


# ── 7. IOSCO : NATURE DES DONNEES ET VERSION DE METHODE ──────
# Charte de gouvernance, section 4 : T = transaction, O = officiel,
# D = declaration, E = estimation calculee, J = jugement.
# Chaque valeur publiee porte `nature` et `version_methode` (charte, section 5).
# Toute nouvelle version doit avoir une entree datee au journal des versions
# de METHODOLOGIE_Indices_RubberSignal (sinon le gardien bloque).

RS_METHODES <- data.frame(
  cle        = c("prix_hebdo", "reference_mensuelle", "apromac", "rsci", "terrain",
                 "pre_rsi", "volatilite", "rapi_ci", "rapi_afrique", "faostat"),
  version    = c("Prix hebdo v1", "Références mensuelles v1", "APROMAC v1", "RSCI v2.1",
                 "Terrain v1", "Pré-RSI v2.1", "Volatilité v1", "RAPI-CI v1", "RAPI-Afrique v1", "Production FAOSTAT v1"),
  # RSCI v2.1 (09/11/2026, decision de l'evaluateur) : taux USD/EUR = moyenne
  # mensuelle BCE du mois de reference TSR20, et non plus le taux du jour.
  # RAPI-Afrique v1 (18/11/2026) : memes regles que RAPI-CI, etendues au Liberia,
  # au Ghana, au Nigeria et au Cameroun (section 11 bis).
  # Pré-RSI v2.1 (18/11/2026) : géopolitique tirée des actualités RSS (script 02).
  date_effet = c("2026-11-03", "2026-11-03", "2026-11-03", "2026-11-09",
                 "2026-11-03", "2026-11-18", "2026-11-03", "2026-11-03", "2026-11-18", "2026-11-18"),
  stringsAsFactors = FALSE
)

rs_version_methode <- function(cle) {
  i <- match(cle, RS_METHODES$cle)
  if (is.na(i)) stop("version de methode inconnue : ", cle)
  RS_METHODES$version[i]
}

# Ajoute nature + version de methode (+ date d'effet) a une fiche de valeur
rs_iosco <- function(x, nature, cle_methode) {
  stopifnot(nature %in% c("T", "O", "D", "E", "J"))
  c(x, list(nature = nature, version_methode = rs_version_methode(cle_methode),
            date_effet_methode = RS_METHODES$date_effet[match(cle_methode, RS_METHODES$cle)]))
}

RS_LEGENDE_NATURE_FR <- "Nature : T = transaction, O = officiel, D = déclaration, E = estimation calculée, J = jugement"
RS_LEGENDE_NATURE_EN <- "Nature: T = transaction, O = official, D = declaration, E = calculated estimate, J = judgement"


# ── 8. LICENCE DES SERIES (decision D1 en attente) ───────────
# Registre des series : publiable = FALSE -> redistribution soumise a licence
# (bourses, LGM/MRB, rtas.sg, IndexMundi). Usage interne uniquement tant que
# la licence n'est pas obtenue (charte, section 5).

RS_REGISTRE_SERIES <- data.frame(
  serie = c("MRB_SMR20", "SGX_TSR20", "LGM", "RTAS_SG", "JPX_TOCOM", "SHFE_RU", "INDEXMUNDI",
            "BM_TSR20", "FMI_PRUBBUSDM", "APROMAC", "RSCI", "TERRAIN_CI", "PRE_RSI", "VOLATILITE",
            "EUROSTAT_COMEXT", "RAPI_CI", "BCE_USD_EUR", "FRED_EXUSEU", "RAPI_AFRIQUE", "FAOSTAT"),
  libelle = c("MRB SMR20 (ex-LGM)", "SGX-SICOM TSR20", "LGM / MRB (site officiel)", "rtas.sg (republication MRB / SGX)",
              "JPX / TOCOM RSS3", "SHFE RU", "IndexMundi",
              "Banque mondiale, Pink Sheet TSR20", "FMI, Global price of Rubber (FRED PRUBBUSDM)",
              "APROMAC, prix bord-champ", "RSCI (calcul RubberSignal Technologies)", "Releve terrain CI",
              "Pre-RSI (calcul RubberSignal Technologies)", "Fourchette de volatilite (calcul RubberSignal Technologies)",
              "Eurostat Comext DS-045409 (importations UE, NC 4001 10 00, 4001 22 00 et 4001 29 00)",
              "RAPI-CI (calcul RubberSignal Technologies : prix CIF UE, composite Asie, decote CI)",
              "BCE, taux de reference USD/EUR", "FRED EXUSEU (Federal Reserve, USD/EUR mensuel)",
              "RAPI-Afrique (calcul RubberSignal Technologies : prix CIF UE par origine africaine, ecart a la CI)",
              "FAOSTAT (FAO), production, superficie recoltee et rendement du caoutchouc naturel (produit 836)"),
  publiable = c(FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE,
                TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE,
                TRUE, TRUE, TRUE, TRUE, TRUE, TRUE),
  licence = c("sous licence", "sous licence", "sous licence", "sous licence", "sous licence",
              "sous licence", "sous licence", "CC BY 4.0", "donnees publiques",
              "publication officielle", "calcul RubberSignal Technologies (entrees publiables)",
              "saisie RubberSignal Technologies", "calcul RubberSignal Technologies", "calcul RubberSignal Technologies (entree BM)",
              "Eurostat : reutilisation libre avec mention de la source (decision 2011/833/UE)",
              "calcul RubberSignal Technologies (entrees Eurostat et BCE)",
              "BCE : reutilisation libre avec mention de la source", "donnees publiques (Federal Reserve, via FRED)",
              "calcul RubberSignal Technologies (entrees Eurostat et BCE)",
              "CC BY 4.0 (FAO, conditions d'utilisation des bases statistiques)"),
  nature = c("O", "T", "O", "O", "T", "T", "O", "T", "T", "O", "E", "D", "E", "E",
             "T", "T", "O", "O", "T", "O"),
  stringsAsFactors = FALSE
)

rs_serie_info <- function(serie) {
  i <- match(serie, RS_REGISTRE_SERIES$serie)
  if (is.na(i)) return(list(serie = serie, publiable = FALSE, licence = "inconnue (non publiable par defaut)",
                            nature = NA_character_, libelle = serie))
  as.list(RS_REGISTRE_SERIES[i, ])
}
rs_serie_publiable <- function(serie) isTRUE(rs_serie_info(serie)$publiable)

# Reglage unique. Defaut TRUE = affichage actuel conserve (decision D1 non tranchee).
# FALSE : seules les series publiables apparaissent dans le titre et le tableau des prix.
rs_publier_sous_licence <- function(v = Sys.getenv("RS_PUBLIER_SOURCES_SOUS_LICENCE", "TRUE")) {
  v <- toupper(trimws(as.character(v)))
  if (v %in% c("TRUE", "T", "1", "OUI", "YES")) return(TRUE)
  if (v %in% c("FALSE", "F", "0", "NON", "NO")) return(FALSE)
  stop("RS_PUBLIER_SOURCES_SOUS_LICENCE : valeur invalide '", v, "' (TRUE ou FALSE)")
}

RS_MENTION_LICENCE_FR <- "cotation hebdomadaire réservée (licence)"
RS_MENTION_LICENCE_EN <- "weekly quote reserved (licence)"


# ── 8 bis. FICHIERS PUBLICS : AUCUNE VALEUR SOUS LICENCE ─────
# Le depot GitHub est public : tout fichier commite est une publication.
# Avec RS_PUBLIER_SOURCES_SOUS_LICENCE = FALSE, aucune valeur d'une serie
# sous licence ne doit y figurer (rapport, JSON, base, historiques, brut).
# Les valeurs restent utilisables pendant le passage (controles internes) ;
# l'historique hebdomadaire sous licence va dans data/prive/ (non commite).

RS_DOSSIER_PRIVE <- "data/prive"

# Les journaux de GitHub Actions d'un depot public sont publics aussi :
# une valeur sous licence n'y est jamais imprimee quand D1 = FALSE.
rs_journal_val <- function(v, serie, publier_licence = rs_publier_sous_licence())
  if (publier_licence || rs_serie_publiable(serie %||% NA_character_)) v else "[sous licence, non affiche]"

# Fichier d'historique hebdomadaire a utiliser pour un indice donne
rs_fichier_hist_tsr20 <- function(indice, publier_licence = rs_publier_sous_licence()) {
  if (publier_licence || rs_serie_publiable(indice %||% NA_character_)) "data/reference/tsr20_hebdo.csv"
  else file.path(RS_DOSSIER_PRIVE, "tsr20_hebdo.csv")
}

# Retire d'un JSON de passage (liste lue avec simplifyVector = FALSE) toute
# valeur issue d'une serie sous licence. Les cles sont gardees (valeur null),
# les sources et dates aussi : on dit qu'une cotation existe, pas sa valeur.
rs_expurger_json <- function(j, publier_licence = rs_publier_sous_licence()) {
  if (publier_licence || !is.list(j)) return(j)
  vider <- function(x, cles) { for (k in cles) if (!is.null(x[[k]]) && !identical(x[[k]], NA)) x[[k]] <- NA; x }
  num_vides <- function(x) { for (k in names(x)) if (is.numeric(x[[k]])) x[[k]] <- NA; x }
  p <- j$prix
  if (is.list(p)) {
    s <- p$synthese
    if (is.list(s) && !rs_serie_publiable(s$indice %||% NA_character_)) {
      s <- vider(s, c("prix_actuel", "prix_chf", "variation_pct", "moyenne_3m", "moyenne_6m", "min_12m", "max_12m"))
      if (!is.null(s$tendance)) s$tendance <- "non publiée (licence)"
      if (is.list(s$prix_hebdo)) s$prix_hebdo <- vider(s$prix_hebdo, "valeur")
      p$synthese <- s
    }
    m <- p$marches_mondiaux
    if (is.list(m)) {
      m <- vider(m, "spread_sicom_lgm")
      for (b in c("lgm", "sicom", "tocom", "shfe"))     # bourses et MRB : toujours sous licence
        if (is.list(m[[b]])) m[[b]] <- vider(m[[b]], c("prix_usd", "prix_orig"))
      p$marches_mondiaux <- m
    }
    for (k in c("historique_hebdo_mensuel", "historique_indexmundi"))
      if (length(p[[k]]) > 0) p[[k]] <- list()
    j$prix <- p
  }
  cand <- j$controle_qualite$tsr20$candidats
  if (is.list(cand)) {
    for (k in names(cand))
      if (is.list(cand[[k]]) && !rs_serie_publiable(cand[[k]]$indice %||% NA_character_))
        cand[[k]] <- num_vides(cand[[k]])
    j$controle_qualite$tsr20$candidats <- cand
  }
  # Regle generale : tout bloc IOSCO marque publiable = FALSE perd sa valeur
  rec <- function(x) {
    if (!is.list(x)) return(x)
    if (identical(x$publiable, FALSE)) x <- vider(x, "valeur")
    for (k in seq_along(x)) if (is.list(x[[k]])) x[[k]] <- rec(x[[k]])
    x
  }
  rec(j)
}

# Valeurs brutes sous licence lues pendant le passage (pour la recherche dans
# les fichiers publics). Seules les valeurs a 2 decimales ou plus sont gardees,
# pour eviter les fausses alertes sur des nombres ronds.
rs_valeurs_licence <- function(j) {
  cand <- j$controle_qualite$tsr20$candidats
  if (!is.list(cand)) return(character())
  v <- unlist(lapply(cand, function(c)
    if (is.list(c) && !rs_serie_publiable(c$indice %||% NA_character_))
      Filter(function(z) is.numeric(z) && length(z) == 1, c) else NULL))
  v <- unique(v[is.finite(v)])
  if (length(v) == 0) return(character())
  txt <- vapply(v, function(z) format(z, trim = TRUE, drop0trailing = TRUE, scientific = FALSE), character(1))
  unname(txt[grepl("\\.[0-9]{2,}$", txt)])
}

# Controle gardien (bloquant). Retourne les infractions (vecteur vide = conforme).
#   json     : liste nommee des JSON de passage a publier (nom = chemin)
#   obs      : data/db/observations.csv ; series : data/db/series.csv
#   hist     : data/reference/tsr20_hebdo.csv (ou NULL)
#   fichiers : chemins des fichiers publics a inspecter ; valeurs : rs_valeurs_licence()
rs_controle_licence <- function(json = list(), obs = NULL, series = NULL, hist = NULL,
                                fichiers = character(), valeurs = character(),
                                publier_licence = rs_publier_sous_licence()) {
  if (publier_licence) return(character())
  out <- character()
  for (f in names(json))
    if (!identical(rs_expurger_json(json[[f]], FALSE), json[[f]]))
      out <- c(out, paste0(f, " : contient une valeur sous licence"))
  if (!is.null(obs) && !is.null(series)) {
    interdites <- series$serie_id[series$publiable != "oui"]
    n <- table(obs$serie_id[obs$serie_id %in% interdites])
    for (s in names(n)) out <- c(out, sprintf("data/db/observations.csv : %d valeur(s) de %s (sous licence)", n[[s]], s))
  }
  if (!is.null(hist) && nrow(hist) > 0) {
    bad <- unique(hist$indice[!vapply(hist$indice, rs_serie_publiable, logical(1))])
    if (length(bad) > 0) out <- c(out, paste0("data/reference/tsr20_hebdo.csv : cotations ",
                                              paste(bad, collapse = ", "), " (sous licence)"))
  }
  im <- fichiers[grepl("indexmundi", basename(fichiers), ignore.case = TRUE)]
  if (length(im) > 0) out <- c(out, paste0(im, " : fichier IndexMundi (sous licence)"))
  if (length(valeurs) > 0) {
    motif <- paste0("(?<![0-9.])(", paste(gsub(".", "\\.", valeurs, fixed = TRUE), collapse = "|"), ")(?![0-9])")
    for (f in fichiers[file.exists(fichiers)]) {
      l <- readLines(f, warn = FALSE, encoding = "UTF-8")
      i <- grep(motif, l, perl = TRUE)
      if (length(i) > 0) out <- c(out, sprintf("%s ligne %d : valeur de cotation sous licence", f, i[1]))
    }
  }
  out
}

# Titre du rapport. hebdo : list(valeur, date, frais, serie) ; bm : list(valeur, periode)
rs_titre_rapport <- function(langue, semaine, annee, hebdo, bm, symbole = "~",
                             publier_licence = rs_publier_sous_licence()) {
  fr <- langue == "fr"
  sem <- if (fr) paste0("Semaine ", semaine, " - ", annee) else paste0("Week ", semaine, " - ", annee)
  tete <- paste0("RubberSignal Technologies #", semaine)
  hebdo_ok <- isTRUE(hebdo$frais) && is.finite(hebdo$valeur %||% NA_real_) &&
    (publier_licence || rs_serie_publiable(hebdo$serie))
  if (hebdo_ok)
    return(paste0(tete, " | TSR20", if (fr) " : " else ": ", hebdo$valeur, " USD/kg (", rs_date_fr(hebdo$date), ") ",
                  if (symbole != "~") paste0(symbole, " ") else "", "| ", sem))
  if (!publier_licence && is.finite(bm$valeur %||% NA_real_))
    return(paste0(tete, " | TSR20 ", if (fr) "Banque mondiale" else "World Bank", if (fr) " : " else ": ",
                  bm$valeur, " USD/kg (", rs_mois_libelle(bm$periode, langue), ") | ", sem))
  paste0(tete, " | ", sem, " | ", if (fr) "Cotation hebdomadaire TSR20 indisponible" else "Weekly TSR20 quote unavailable")
}

# Tableau des prix. lignes : liste de list(serie, libelle, valeur, date, source, nature, statut)
rs_tableau_prix <- function(lignes, langue = "fr", publier_licence = rs_publier_sous_licence()) {
  fr <- langue == "fr"
  garde <- Filter(function(l) publier_licence || rs_serie_publiable(l$serie), lignes)
  retire <- length(garde) < length(lignes)
  entete <- if (fr) "| Série | Valeur | Date de la valeur | Source | Nature | Statut |\n|---|---|---|---|---|---|\n"
            else "| Series | Value | Value date | Source | Nature | Status |\n|---|---|---|---|---|---|\n"
  corps <- vapply(garde, function(l) paste0("| ", l$libelle, " | ", l$valeur, " | ", l$date, " | ",
                                             l$source, " | ", l$nature %||% "—", " | ", l$statut, " |\n"), character(1))
  paste0(entete, paste(corps, collapse = ""),
         if (retire) paste0("\n*", if (fr) "Cotation hebdomadaire réservée (licence)" else "Weekly quote reserved (licence)",
                            if (fr) " : non reproduite dans cette publication.*\n" else ": not reproduced in this publication.*\n")
         else "", "\n")
}


# ── 9. PRE-RSI : composantes, sens, poids, seuil ─────────────
# Convention : chaque composante est ramenee a un score 0-100 ORIENTE PRIX
#   > 55 = pousse le prix a la hausse, < 45 = a la baisse, 45-55 = neutre.
# Sens de chaque composante (verifie en mission 2, novembre 2026) :
#   meteo   : score d'offre eleve = offre abondante = BAISSIER -> score inverse
#             (classes du module 1 : >=75 abondante -> 30 ; 50-74 normale -> 50 ;
#              25-49 sous pression -> 70 ; <25 perturbee -> 85)
#   devises : yuan fort (USD/CNY < moyenne 12 mois - 2 %) = demande chinoise
#             soutenue = HAUSSIER (70) ; yuan faible (> +2 %) = BAISSIER (30)
#   demande : score demande aval utilise tel quel (eleve = HAUSSIER)
#   terrain : sentiment planteurs 1-5 ramene a 0-100 par (s - 1) / 4 x 100
#             (3/5 = 50 = neutre ; l'ancienne formule s/5 donnait 60 pour 3/5)
#   geo     : articles de tensions sur l'offre (secheresse, inondations, greves,
#             sanctions) = risque sur l'offre = HAUSSIER : 1-2 -> 50, 3-4 -> 60,
#             5 et plus -> 70. 0 article ou API indisponible -> NA (pas de donnee)
#             (ancienne regle : 0 article = 65 « aucune tension », et plus de
#              tensions = plus baissier, contraire au libelle « risque sur l'offre »)
# Poids nominaux (non backtestes) : meteo 25 %, devises 20 %, demande 25 %,
#   terrain 15 %, geopolitique 15 % (total 100 %).
# Renormalisation : score = somme(poids_i x score_i) / somme(poids_i) sur les
#   seules composantes disponibles (score non NA).
# Seuil : moins de 3 composantes disponibles -> Pre-RSI NON PUBLIE (NA).

RS_PRE_RSI_POIDS <- c(meteo = 0.25, devises = 0.20, demande = 0.25, terrain = 0.15, geo = 0.15)
RS_PRE_RSI_MIN_COMPOSANTES <- 3
RS_PRE_RSI_NOMS_FR <- c(meteo = "Météo / offre (4 zones)", devises = "Devises (yuan)",
                        demande = "Demande industrielle", terrain = "Terrain CI", geo = "Géopolitique")
RS_PRE_RSI_NOMS_EN <- c(meteo = "Weather / supply (4 zones)", devises = "Currencies (yuan)",
                        demande = "Industrial demand", terrain = "CI field data", geo = "Geopolitics")

rs_pre_rsi_meteo <- function(score_offre) {
  s <- suppressWarnings(as.numeric(score_offre))
  if (length(s) != 1 || !is.finite(s)) return(NA_real_)
  if (s >= 75) 30 else if (s >= 50) 50 else if (s >= 25) 70 else 85
}
rs_pre_rsi_devise <- function(ecart_cny_pct) {
  e <- suppressWarnings(as.numeric(ecart_cny_pct))
  if (length(e) != 1 || !is.finite(e)) return(NA_real_)
  if (e < -2) 70 else if (e > 2) 30 else 50
}
rs_pre_rsi_demande <- function(score_demande) {
  s <- suppressWarnings(as.numeric(score_demande))
  if (length(s) != 1 || !is.finite(s)) NA_real_ else min(100, max(0, s))
}
rs_pre_rsi_terrain <- function(sentiment_1_5) {
  s <- suppressWarnings(as.numeric(sentiment_1_5))
  if (length(s) != 1 || !is.finite(s) || s < 1 || s > 5) return(NA_real_)
  round((s - 1) / 4 * 100)
}
rs_pre_rsi_geo <- function(nb_articles) {
  n <- suppressWarnings(as.numeric(nb_articles))
  if (length(n) != 1 || !is.finite(n) || n <= 0) return(NA_real_)
  if (n <= 2) 50 else if (n <= 4) 60 else 70
}

# Pré-RSI v2.1 : composante géopolitique tirée du bloc `actualites` du JSON
# (script 02). nb_articles = titres de la semaine marqués « tension ».
# Collecte indisponible ou aucun titre de tension : NA (composante retirée).
rs_geo_depuis_actualites <- function(actu, date_collecte = Sys.Date()) {
  base <- list(source = "Actualités de la semaine (script 02, flux RSS), titres marqués « tension »",
               date_debut = as.character(as.Date(date_collecte) - 7), date_fin = as.character(as.Date(date_collecte)))
  if (is.null(actu) || !identical(actu$statut, "ok"))
    return(c(list(nb_articles = NA_integer_, statut = "actualites_indisponibles",
                  signal = "Données indisponibles (collecte d'actualités sans résultat)", articles = list()), base))
  arts <- Filter(function(a) isTRUE(a$tension), actu$tous_articles %||% list())
  nb <- length(arts)
  if (nb == 0)
    return(c(list(nb_articles = NA_integer_, statut = "aucun_article_tension",
                  signal = "Aucun titre sur des tensions cette semaine — composante retirée", articles = list()), base))
  signal <- if (nb <= 2) "Tensions mineures à surveiller" else if (nb <= 4) "Tensions modérées — risque sur l'offre"
            else "Tensions significatives — impact potentiel"
  c(list(nb_articles = nb, statut = "ok", signal = signal,
         articles = lapply(arts, function(a) list(titre = a$titre, source = a$source, url = a$lien, date = a$date))), base)
}

rs_sens_prix <- function(score) {
  if (length(score) != 1 || !is.finite(score)) return(NA_character_)
  if (score > 55) "hausse" else if (score < 45) "baisse" else "neutre"
}

rs_pre_rsi_libelle <- function(score, langue = "fr") {
  if (length(score) != 1 || !is.finite(score))
    return(if (langue == "fr") "Non publié" else "Not published")
  fr <- c("Haussier — conditions favorables", "Légèrement haussier — marché bien orienté",
          "Neutre — marché équilibré", "Légèrement baissier — pression sur les prix",
          "Baissier — conditions défavorables")
  en <- c("Bullish — favourable conditions", "Slightly bullish — market well oriented",
          "Neutral — balanced market", "Slightly bearish — pressure on prices",
          "Bearish — unfavourable conditions")
  i <- if (score >= 70) 1 else if (score > 55) 2 else if (score >= 45) 3 else if (score > 30) 4 else 5
  if (langue == "fr") fr[i] else en[i]
}

# scores : vecteur nomme (meteo, devises, demande, terrain, geo), NA = absent
rs_pre_rsi <- function(scores, poids = RS_PRE_RSI_POIDS, min_comp = RS_PRE_RSI_MIN_COMPOSANTES) {
  scores <- scores[names(poids)]
  names(scores) <- names(poids)
  dispo  <- is.finite(scores)
  n      <- sum(dispo)
  p_eff  <- ifelse(dispo, poids / sum(poids[dispo]), 0)
  score  <- if (n >= min_comp) round(sum(scores[dispo] * p_eff[dispo])) else NA_real_
  list(score = score, publie = n >= min_comp, n_disponibles = n, min_composantes = min_comp,
       scores = as.list(scores), poids_nominaux = as.list(poids), poids_effectifs = as.list(round(p_eff, 4)),
       contributions = as.list(ifelse(dispo, round(scores * p_eff, 2), NA_real_)),
       sens = as.list(vapply(scores, rs_sens_prix, character(1))),
       composantes_absentes = names(poids)[!dispo],
       signal = rs_pre_rsi_libelle(score, "fr"), signal_en = rs_pre_rsi_libelle(score, "en"),
       raison_non_publie = if (n >= min_comp) NA_character_ else
         sprintf("%d composante(s) disponible(s) sur %d : minimum %d", n, length(poids), min_comp))
}

# Coherence : (1) le libelle correspond au score ; (2) un score haussier a au moins
# une composante haussiere, un score baissier au moins une composante baissiere.
rs_pre_rsi_coherent <- function(res) {
  if (!isTRUE(res$publie)) return(is.na(res$score) && identical(res$signal, rs_pre_rsi_libelle(NA)))
  if (!identical(res$signal, rs_pre_rsi_libelle(res$score))) return(FALSE)
  sens <- unlist(res$sens)
  s <- rs_sens_prix(res$score)
  if (identical(s, "hausse")) return(any(sens == "hausse", na.rm = TRUE))
  if (identical(s, "baisse")) return(any(sens == "baisse", na.rm = TRUE))
  TRUE
}


# ── 9 bis. DEVISES (script 04) : jamais de taux de secours ───
# d = reponse ExchangeRate API deja lue (liste) ou NULL si l'appel a echoue.
# Taux absent -> NA + alerte ; date = date de mise a jour annoncee par l'API.

RS_DEVISES <- c(USD_CNY = "CNY", USD_MYR = "MYR", USD_XOF = "XOF", USD_IDR = "IDR", USD_CHF = "CHF")
RS_DEVISES_CHIFFRES <- c(USD_CNY = 4, USD_MYR = 4, USD_XOF = 2, USD_IDR = 0, USD_CHF = 4)

rs_devises_lire <- function(d, source = "ExchangeRate API") {
  out <- c(as.list(setNames(rep(NA_real_, length(RS_DEVISES)), names(RS_DEVISES))),
           list(source = source, date = NA_character_, statut = "indisponible", alertes = character()))
  r <- if (is.list(d)) (d$conversion_rates %||% d$rates) else NULL
  if (is.null(r) || length(r) == 0) {
    out$alertes <- paste0("Devises : ", source, " indisponible ou sans taux - valeurs NA, aucune valeur de secours")
    return(out)
  }
  for (k in names(RS_DEVISES)) {
    v <- suppressWarnings(as.numeric(r[[RS_DEVISES[[k]]]] %||% NA))
    if (length(v) == 1 && is.finite(v) && v > 0) out[[k]] <- round(v, RS_DEVISES_CHIFFRES[[k]])
    else out$alertes <- c(out$alertes, paste0("Devises : taux ", k, " absent de la reponse - NA"))
  }
  maj <- suppressWarnings(as.numeric(d$time_last_update_unix %||% NA))
  if (length(maj) == 1 && is.finite(maj))
    out$date <- as.character(as.Date(as.POSIXct(maj, origin = "1970-01-01", tz = "UTC")))
  else out$alertes <- c(out$alertes, "Devises : date de mise a jour absente de la reponse")
  n_ok <- sum(vapply(names(RS_DEVISES), function(k) is.finite(out[[k]]), logical(1)))
  out$statut <- if (n_ok == length(RS_DEVISES)) "ok" else if (n_ok > 0) "partiel" else "indisponible"
  out
}


# ── 10. VOLATILITE HISTORIQUE (Monte Carlo) ──────────────────
# Estimee sur la serie mensuelle Banque mondiale TSR20 (Pink Sheet) :
#   rendements logarithmiques mensuels r_t = ln(P_t / P_t-1), mois consecutifs
#   uniquement, fenetre = n_mois derniers rendements (defaut 60 = 5 ans) ;
#   volatilite annuelle = ecart-type(r) x sqrt(12) ; derive annuelle = moyenne(r) x 12
#   (calculee pour information, NON utilisee : la simulation est sans derive).
# Minimum 24 rendements, sinon NULL (pas de simulation).

rs_volatilite_historique <- function(periodes, prix, n_mois = 60, min_obs = 24) {
  d <- data.frame(periode = as.character(periodes), prix = suppressWarnings(as.numeric(prix)),
                  stringsAsFactors = FALSE)
  d <- d[grepl("^[0-9]{4}-[0-9]{2}$", d$periode) & is.finite(d$prix) & d$prix > 0, , drop = FALSE]
  d <- d[!duplicated(d$periode), , drop = FALSE]
  d <- d[order(d$periode), , drop = FALSE]
  if (nrow(d) < 2) return(NULL)
  idx <- as.integer(substr(d$periode, 1, 4)) * 12 + as.integer(substr(d$periode, 6, 7))
  r   <- diff(log(d$prix))
  ok  <- diff(idx) == 1
  r   <- r[ok]; fin_r <- d$periode[-1][ok]
  if (length(r) > n_mois) { r <- utils::tail(r, n_mois); fin_r <- utils::tail(fin_r, n_mois) }
  if (length(r) < min_obs) return(NULL)
  debut <- rs_mois_precedent(fin_r[1])
  list(volatilite_annuelle = round(stats::sd(r) * sqrt(12), 4),
       derive_annuelle_estimee = round(mean(r) * 12, 4),
       erreur_type_derive = round(stats::sd(r) / sqrt(length(r)) * 12, 4),
       n_rendements = length(r), periode_debut = debut, periode_fin = utils::tail(fin_r, 1),
       methode = paste0("Ecart-type des rendements logarithmiques mensuels x sqrt(12), ",
                        length(r), " rendements de ", debut, " a ", utils::tail(fin_r, 1),
                        " (mois consecutifs uniquement)"))
}

# Quantiles analytiques d'un GBM sans derive (mediane = prix de depart)
rs_quantile_gbm <- function(prix0, vol_annuelle, horizon_sem, p)
  prix0 * exp(stats::qnorm(p) * vol_annuelle * sqrt(horizon_sem / 52))


# ── 11. RAPI-CI v1 : DOUANES UE (Eurostat Comext DS-045409) ──
# Methodologie, section 1 :
#   prix CIF UE (EUR/kg) = valeur declaree (EUR) / (quantite en 100 kg x 100)
#   USD/kg               = EUR/kg x taux USD/EUR moyen du mois (BCE ; FRED EXUSEU
#                          en source secondaire, signalee sur la valeur)
#   composite Asie       = somme des valeurs / somme des quantites (TH, ID, MY, VN)
#                          -> NA si un des 4 partenaires manque (panier incomplet)
#   decote CI            = prix CI / composite Asie - 1 (en %, calcule en EUR)
# Controles : < 5 000 t CI dans le mois -> faible_liquidite ;
#             |variation mensuelle du prix CI EUR/kg| > 15 % -> alerte_variation
#             (mois consecutifs uniquement, jamais de suppression) ;
#             revision Eurostat : detectee par la base (scripts/00_base.R).
# Nature : T pour les prix CIF, E pour la decote. Version : RAPI-CI v1.

RS_RAPI_PRODUIT            <- "40012200"
RS_RAPI_PRODUIT_LIBELLE    <- "NC 4001 22 00"
RS_RAPI_PARTENAIRE_CI      <- "CI"
RS_RAPI_PARTENAIRES_ASIE   <- c("TH", "ID", "MY", "VN")
RS_RAPI_SEUIL_LIQUIDITE_T  <- 5000
RS_RAPI_SEUIL_VARIATION    <- 0.15
RS_RAPI_SOURCE             <- "Eurostat Comext (DS-045409)"
RS_RAPI_URL_BASE           <- "https://ec.europa.eu/eurostat/api/comext/dissemination/statistics/1.0/data/DS-045409"

# Lecture d'une reponse JSON-stat 2.0 de l'API Comext (texte ou liste deja lue).
# Les valeurs sont indexees par position (cles "0", "1"...) dans l'ordre
# ligne par ligne des dimensions (`id`, `size`) ; une cle absente = trou -> NA.
# Retour : data.frame long (une ligne par combinaison de dimensions), attribut
# "updated" = date de mise a jour Eurostat (AAAA-MM-JJ).
rs_comext_lire <- function(x) {
  j <- if (is.character(x)) jsonlite::fromJSON(paste(x, collapse = "\n"), simplifyVector = FALSE) else x
  if (is.null(j$id) || is.null(j$size) || is.null(j$dimension))
    stop("Comext : reponse sans structure JSON-stat (id/size/dimension absents)")
  ids  <- unlist(j$id); size <- as.integer(unlist(j$size))
  if (length(ids) != length(size)) stop("Comext : id et size incoherents")
  cats <- lapply(ids, function(d) {
    ix <- unlist(j$dimension[[d]]$category$index)
    if (is.null(ix)) stop("Comext : dimension sans index : ", d)
    names(sort(ix))
  })
  names(cats) <- ids
  if (!identical(unname(lengths(cats)), size)) stop("Comext : taille des dimensions incoherente")
  # ordre ligne par ligne : la derniere dimension varie le plus vite
  stride <- rev(cumprod(rev(c(size[-1], 1L))))
  grille <- expand.grid(rev(cats), KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)[, ids, drop = FALSE]
  pos <- Reduce(`+`, lapply(seq_along(ids), function(k) (match(grille[[ids[k]]], cats[[ids[k]]]) - 1L) * stride[k]))
  vals <- j$value %||% list()
  if (is.list(vals) && is.null(names(vals)) && length(vals) > 0) names(vals) <- as.character(seq_along(vals) - 1L)
  grille$valeur <- vapply(as.character(pos), function(k) {
    v <- vals[[k]]
    if (is.null(v)) NA_real_ else suppressWarnings(as.numeric(v))
  }, numeric(1), USE.NAMES = FALSE)
  maj <- as.character(j$updated %||% NA_character_)
  attr(grille, "updated") <- if (is.na(maj)) NA_character_ else substr(maj, 1, 10)
  grille
}

# Tableau large : periode, partenaire, valeur_eur, quantite_100kg
rs_comext_large <- function(long) {
  need <- c("time", "partner", "indicators", "valeur")
  if (!all(need %in% names(long))) stop("Comext : colonnes manquantes (time/partner/indicators)")
  cle <- unique(long[, c("time", "partner")])
  get <- function(ind) {
    s <- long[long$indicators == ind, , drop = FALSE]
    s$valeur[match(paste(cle$time, cle$partner), paste(s$time, s$partner))]
  }
  out <- data.frame(periode = cle$time, partenaire = cle$partner,
                    valeur_eur = get("VALUE_IN_EUROS"), quantite_100kg = get("QUANTITY_IN_100KG"),
                    stringsAsFactors = FALSE)
  out <- out[order(out$periode, out$partenaire), , drop = FALSE]
  rownames(out) <- NULL
  attr(out, "updated") <- attr(long, "updated")
  out
}

# Prix unitaire EUR/kg ; NA si valeur ou quantite absente ou nulle
rs_prix_cif_eur_kg <- function(valeur_eur, quantite_100kg) {
  ok <- is.finite(valeur_eur) & is.finite(quantite_100kg) & quantite_100kg > 0
  ifelse(ok, valeur_eur / (quantite_100kg * 100), NA_real_)
}

# Composite pondere par les volumes : somme des valeurs / somme des quantites.
# Panier incomplet (un partenaire attendu sans valeur ou quantite) -> NA.
rs_composite_pondere <- function(valeurs_eur, quantites_100kg, partenaires,
                                 attendus = RS_RAPI_PARTENAIRES_ASIE) {
  ok <- is.finite(valeurs_eur) & is.finite(quantites_100kg) & quantites_100kg > 0
  manquants <- setdiff(attendus, partenaires[ok])
  if (length(manquants) > 0)
    return(list(eur_kg = NA_real_, valeur_eur = NA_real_, quantite_100kg = NA_real_,
                complet = FALSE, manquants = manquants))
  ok <- ok & partenaires %in% attendus
  list(eur_kg = sum(valeurs_eur[ok]) / (sum(quantites_100kg[ok]) * 100),
       valeur_eur = sum(valeurs_eur[ok]), quantite_100kg = sum(quantites_100kg[ok]),
       complet = TRUE, manquants = character())
}

rs_decote_pct <- function(prix_ci, prix_ref) {
  ifelse(is.finite(prix_ci) & is.finite(prix_ref) & prix_ref > 0, (prix_ci / prix_ref - 1) * 100, NA_real_)
}

# Index de mois (pour tester la consecutivite) : "2026-08" -> 2026 * 12 + 8
rs_mois_index <- function(p) as.integer(substr(p, 1, 4)) * 12L + as.integer(substr(p, 6, 7))

# Calcul RAPI-CI par mois.
#   large : sortie de rs_comext_large (ou reconstruite depuis la base)
#   taux  : data.frame(periode, taux_usd_eur, source) ; NULL ou mois absent -> USD NA
# Retour : un data.frame, une ligne par mois ou la CI a une valeur ou une quantite.
rs_rapi_calcul <- function(large, taux = NULL, seuil_t = RS_RAPI_SEUIL_LIQUIDITE_T,
                           seuil_var = RS_RAPI_SEUIL_VARIATION, asie = RS_RAPI_PARTENAIRES_ASIE) {
  ci <- large[large$partenaire == RS_RAPI_PARTENAIRE_CI &
                (is.finite(large$valeur_eur) | is.finite(large$quantite_100kg)), , drop = FALSE]
  ci <- ci[order(ci$periode), , drop = FALSE]
  if (nrow(ci) == 0) return(data.frame())
  rows <- lapply(seq_len(nrow(ci)), function(i) {
    p  <- ci$periode[i]
    a  <- large[large$periode == p & large$partenaire %in% asie, , drop = FALSE]
    cp <- rs_composite_pondere(a$valeur_eur, a$quantite_100kg, a$partenaire, asie)
    tx <- if (!is.null(taux) && nrow(taux) > 0) taux[taux$periode == p, , drop = FALSE] else data.frame()
    t_val <- if (nrow(tx) > 0) as.numeric(tx$taux_usd_eur[1]) else NA_real_
    t_src <- if (nrow(tx) > 0) as.character(tx$source[1]) else NA_character_
    eur   <- rs_prix_cif_eur_kg(ci$valeur_eur[i], ci$quantite_100kg[i])
    vol_t <- if (is.finite(ci$quantite_100kg[i])) ci$quantite_100kg[i] / 10 else NA_real_
    data.frame(periode = p, ci_valeur_eur = ci$valeur_eur[i], ci_quantite_100kg = ci$quantite_100kg[i],
               volume_ci_t = vol_t, ci_eur_kg = eur, taux_usd_eur = t_val, taux_source = t_src,
               ci_usd_kg = eur * t_val,
               asie_valeur_eur = cp$valeur_eur, asie_quantite_100kg = cp$quantite_100kg,
               asie_eur_kg = cp$eur_kg, asie_usd_kg = cp$eur_kg * t_val,
               asie_complet = cp$complet, asie_manquants = paste(cp$manquants, collapse = ","),
               decote_pct = rs_decote_pct(eur, cp$eur_kg),
               faible_liquidite = is.finite(vol_t) && vol_t < seuil_t,
               stringsAsFactors = FALSE)
  })
  d <- do.call(rbind, rows)
  idx <- rs_mois_index(d$periode)
  prec <- c(NA_real_, utils::head(d$ci_eur_kg, -1))
  consec <- c(FALSE, diff(idx) == 1)
  d$variation_pct <- ifelse(consec & is.finite(d$ci_eur_kg) & is.finite(prec), (d$ci_eur_kg / prec - 1) * 100, NA_real_)
  d$alerte_variation <- is.finite(d$variation_pct) & abs(d$variation_pct) > seuil_var * 100
  d
}

# Fraicheur d'une serie douaniere : Eurostat publie le mois M environ 6 a 7
# semaines apres sa fin. La valeur est la « derniere valeur disponible » tant
# que la mise a jour Eurostat a 45 jours ou moins ; au-dela : « perime ».
# L'age depuis la fin de la periode est toujours donne (information).
rs_rapi_fraicheur <- function(date_maj, periode, date_ref = Sys.Date(), max_jours = RS_MAX_JOURS_MENSUEL) {
  f <- rs_fraicheur(date_maj, date_ref, max_jours)
  fin <- if (length(periode) == 1 && !is.na(periode)) seq(rs_mois_vers_date(periode), by = "1 month", length.out = 2)[2] - 1 else NA
  list(statut = if (identical(f$statut, "frais")) "derniere_valeur_disponible" else f$statut,
       age_jours_maj = f$age_jours,
       age_jours_fin_periode = if (is.na(fin)) NA_real_ else as.numeric(as.Date(date_ref) - fin),
       max_jours = max_jours)
}

# Phrase de lecture factuelle, construite UNIQUEMENT a partir des chiffres
# d'une ligne du bloc rapi_ci du JSON (liste : periode, ci_usd_kg, ci_eur_kg,
# asie_usd_kg, decote_pct, bm_tsr20_usd_kg, ecart_ci_bm_pct). La decote est un
# ecart de prix observe : aucun jugement (pas de « manque a gagner »).
rs_rapi_phrase <- function(m, langue = "fr") {
  fr <- langue == "fr"
  n <- function(x) { v <- suppressWarnings(as.numeric(unlist(x %||% NA))); if (length(v) == 1) v else NA_real_ }
  ci_usd <- n(m$ci_usd_kg); ci_eur <- n(m$ci_eur_kg); asie <- n(m$asie_usd_kg)
  dec <- n(m$decote_pct); bm <- n(m$bm_tsr20_usd_kg); ec <- n(m$ecart_ci_bm_pct)
  mois <- rs_mois_libelle(m$periode, langue)
  if (!is.finite(ci_eur)) return(if (fr) paste0("Prix CIF UE du caoutchouc ivoirien indisponible pour ", mois, ".")
                                 else paste0("EU CIF price of Ivorian rubber unavailable for ", mois, "."))
  f3 <- function(x) rs_rapi_fmt(x, 3)
  prix <- if (is.finite(ci_usd)) paste0(f3(ci_usd), " USD/kg (", f3(ci_eur), " €/kg)") else paste0(f3(ci_eur), " €/kg")
  p1 <- if (fr) paste0("En ", mois, ", le caoutchouc ivoirien (", RS_RAPI_PRODUIT_LIBELLE, ") est entré dans l'UE à ", prix)
        else paste0("In ", mois, ", Ivorian rubber (", RS_RAPI_PRODUIT_LIBELLE, ") entered the EU at ", prix)
  asie_txt <- if (is.finite(asie)) paste0(" (", f3(asie), " USD/kg)") else ""
  p1 <- paste0(p1, if (is.finite(dec)) {
    if (fr) paste0(", soit ", rs_rapi_fmt(abs(dec), 1), " % ",
                   if (dec < 0) "sous le" else if (dec > 0) "au-dessus du" else "au niveau du",
                   " composite asiatique", asie_txt, ".")
    else paste0(", i.e. ", rs_rapi_fmt(abs(dec), 1), "% ", if (dec < 0) "below" else if (dec > 0) "above" else "level with",
                " the Asian composite", asie_txt, ".")
  } else if (fr) " ; composite asiatique indisponible pour ce mois." else "; Asian composite unavailable for this month.")
  p2 <- if (is.finite(bm) && is.finite(ec)) {
    if (fr) paste0(" Au même mois, le TSR20 Banque mondiale était de ", bm, " USD/kg ; le prix CIF UE ivoirien s'en écarte de ",
                   rs_rapi_fmt(ec, 1, signe = TRUE), " % (prix de nature différente : rendu frontière UE contre cotation SGX).")
    else paste0(" In the same month, the World Bank TSR20 stood at ", bm, " USD/kg; the Ivorian EU CIF price differs from it by ",
                rs_rapi_fmt(ec, 1, signe = TRUE), "% (different price bases: delivered EU border vs SGX quote).")
  } else if (fr) " TSR20 Banque mondiale du même mois indisponible." else " World Bank TSR20 for the same month unavailable."
  paste0(p1, p2)
}

# Affichage : nombre fixe de decimales (convention : USD/kg et EUR/kg a 3 decimales),
# signe explicite en option ; NA -> "—"
rs_rapi_fmt <- function(x, d, signe = FALSE) {
  v <- suppressWarnings(as.numeric(unlist(x %||% NA)))
  if (length(v) != 1 || !is.finite(v)) return("—")
  s <- formatC(v, format = "f", digits = d)
  if (signe && v > 0) paste0("+", s) else s
}

RS_RAPI_LIMITES_FR <- c(
  "prix **rendu frontière UE** (CIF : fret et assurance compris), pas un prix FOB ;",
  "la valeur en douane reflète des contrats souvent signés plusieurs semaines avant l'arrivée : l'écart se lit sur une tendance, pas mois par mois ;",
  "le code NC 4001 22 00 regroupe plusieurs grades (TSR10, TSR20…) ;"
)
RS_RAPI_LIMITES_EN <- c(
  "**delivered EU-border** price (CIF: freight and insurance included), not an FOB price;",
  "customs values reflect contracts often signed several weeks before arrival: read the gap as a trend, not month by month;",
  "CN code 4001 22 00 pools several grades (TSR10, TSR20…);"
)


# ── 11 bis. RAPI-AFRIQUE v1 : AUTRES ORIGINES AFRICAINES (18/11/2026) ──
# Meme source, memes formules et memes controles que RAPI-CI (section 11),
# appliques a chaque origine africaine qui exporte chaque mois vers l'UE :
#   prix CIF UE (EUR/kg)  = valeur declaree / (quantite en 100 kg x 100)
#   USD/kg                = EUR/kg x taux USD/EUR moyen BCE du mois (FRED en secours)
#   ecart a la CI (%)     = (prix CIF origine / prix CIF CI du meme mois - 1) x 100
# Seuil de liquidite propre (500 t/mois) : ces origines exportent 10 a 30 fois
# moins que la CI ; en dessous, le prix unitaire depend de quelques lots.
# Produits suivis en volume : NC 4001 22 00 (TSNR, base des prix), 4001 29 00
# (autres formes seches) et 4001 10 00 (latex). Les prix ne sont calcules que
# sur le TSNR : les autres produits ne sont pas comparables entre eux.
# Selection des origines : valeur TSNR chaque mois sur 2025-2026 (verifie le
# 18/11/2026) ; Guinee et Gabon exclus (moins de 5 mois sur 9 en 2026).

RS_AFR_PARTENAIRES <- c("CI", "LR", "GH", "NG", "CM")
RS_AFR_NOMS <- list(CI = c("Côte d'Ivoire", "Côte d'Ivoire", "la Côte d'Ivoire"),
                    LR = c("Liberia", "Liberia", "le Liberia"),
                    GH = c("Ghana", "Ghana", "le Ghana"),
                    NG = c("Nigeria", "Nigeria", "le Nigeria"),
                    CM = c("Cameroun", "Cameroon", "le Cameroun"))
RS_AFR_PRODUITS <- data.frame(
  code = c("40012200", "40012900", "40011000"),
  cle  = c("tsnr", "autres", "latex"),
  libelle_nc = c("NC 4001 22 00", "NC 4001 29 00", "NC 4001 10 00"),
  libelle_fr = c("caoutchouc techniquement spécifié (TSNR)", "autres formes sèches", "latex"),
  libelle_en = c("technically specified rubber (TSNR)", "other dry forms", "latex"),
  stringsAsFactors = FALSE)
RS_AFR_SEUIL_LIQUIDITE_T <- 500

# Identifiant de serie brute : le TSNR garde les identifiants RAPI-CI
# (COMEXT_VAL_CI...) ; les autres produits portent leur code NC en suffixe.
rs_afr_id_brut <- function(type, partenaire, produit = RS_RAPI_PRODUIT) {
  stopifnot(type %in% c("VAL", "QTE"))
  ifelse(produit == RS_RAPI_PRODUIT, paste0("COMEXT_", type, "_", partenaire),
         paste0("COMEXT_", type, "_", partenaire, "_", produit))
}

# Tableau large par produit : periode, partenaire, produit, valeur_eur, quantite_100kg.
# Reponse sans dimension produit -> produit = RS_RAPI_PRODUIT.
rs_comext_large_produits <- function(long) {
  if (!"product" %in% names(long)) long$product <- RS_RAPI_PRODUIT
  morceaux <- lapply(unique(long$product), function(k) {
    x <- rs_comext_large(long[long$product == k, , drop = FALSE])
    if (nrow(x) == 0) return(NULL)
    x$produit <- k; x
  })
  out <- do.call(rbind, morceaux)
  if (is.null(out)) out <- data.frame(periode = character(), partenaire = character(), valeur_eur = numeric(),
                                      quantite_100kg = numeric(), produit = character(), stringsAsFactors = FALSE)
  out <- out[order(out$produit, out$periode, out$partenaire), , drop = FALSE]
  rownames(out) <- NULL
  attr(out, "updated") <- attr(long, "updated")
  out
}

# Calcul par origine et par mois, sur le TSNR uniquement.
#   large : periode, partenaire, valeur_eur, quantite_100kg (CI comprise, pour l'ecart)
#   taux  : data.frame(periode, taux_usd_eur, source) ou NULL
# Retour : une ligne par (origine hors CI, mois ou l'origine a une valeur ou une quantite).
rs_afrique_calcul <- function(large, taux = NULL, origines = setdiff(RS_AFR_PARTENAIRES, RS_RAPI_PARTENAIRE_CI),
                              seuil_t = RS_AFR_SEUIL_LIQUIDITE_T, seuil_var = RS_RAPI_SEUIL_VARIATION) {
  vide <- data.frame(periode = character(), partenaire = character(), vol_t = numeric(), eur_kg = numeric(),
                     usd_kg = numeric(), taux_usd_eur = numeric(), taux_source = character(), ci_eur_kg = numeric(),
                     ecart_ci_pct = numeric(), faible_liquidite = logical(), variation_pct = numeric(),
                     alerte_variation = logical(), stringsAsFactors = FALSE)
  if (is.null(large) || nrow(large) == 0) return(vide)
  ci <- large[large$partenaire == RS_RAPI_PARTENAIRE_CI, , drop = FALSE]
  ci_eur <- rs_prix_cif_eur_kg(ci$valeur_eur, ci$quantite_100kg)
  rows <- lapply(origines, function(p) {
    s <- large[large$partenaire == p & (is.finite(large$valeur_eur) | is.finite(large$quantite_100kg)), , drop = FALSE]
    if (nrow(s) == 0) return(NULL)
    s <- s[order(s$periode), , drop = FALSE]
    eur <- rs_prix_cif_eur_kg(s$valeur_eur, s$quantite_100kg)
    vol <- ifelse(is.finite(s$quantite_100kg), s$quantite_100kg / 10, NA_real_)
    ix  <- if (!is.null(taux) && nrow(taux) > 0) match(s$periode, taux$periode) else rep(NA_integer_, nrow(s))
    t_val <- if (!is.null(taux) && nrow(taux) > 0) as.numeric(taux$taux_usd_eur[ix]) else rep(NA_real_, nrow(s))
    t_src <- if (!is.null(taux) && nrow(taux) > 0) as.character(taux$source[ix]) else rep(NA_character_, nrow(s))
    cie <- ci_eur[match(s$periode, ci$periode)]
    idx <- rs_mois_index(s$periode)
    prec <- c(NA_real_, utils::head(eur, -1))
    consec <- c(FALSE, diff(idx) == 1)
    var <- ifelse(consec & is.finite(eur) & is.finite(prec), (eur / prec - 1) * 100, NA_real_)
    data.frame(periode = s$periode, partenaire = p, vol_t = vol, eur_kg = eur, usd_kg = eur * t_val,
               taux_usd_eur = t_val, taux_source = t_src, ci_eur_kg = cie,
               ecart_ci_pct = rs_decote_pct(eur, cie),
               faible_liquidite = is.finite(vol) & vol < seuil_t,
               variation_pct = var, alerte_variation = is.finite(var) & abs(var) > seuil_var * 100,
               stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  if (is.null(out)) return(vide)
  rownames(out) <- NULL
  out
}

# Phrase factuelle sur le dernier mois commun, construite uniquement a partir
# des lignes de rs_afrique_calcul (aucun jugement).
rs_afrique_phrase <- function(d, langue = "fr") {
  fr <- langue == "fr"
  if (is.null(d) || nrow(d) == 0) return(if (fr) "Aucune donnée douanière pour les autres origines africaines."
                                         else "No customs data for the other African origins.")
  per <- max(d$periode[is.finite(d$ecart_ci_pct)], na.rm = TRUE)
  x <- d[d$periode == per & is.finite(d$ecart_ci_pct), , drop = FALSE]
  if (nrow(x) == 0) return(if (fr) "Écart à la Côte d'Ivoire indisponible." else "Gap to Côte d'Ivoire unavailable.")
  nom <- function(p) RS_AFR_NOMS[[p]][if (fr) 1 else 2]
  x <- x[order(x$ecart_ci_pct), , drop = FALSE]
  bas <- x[1, ]; haut <- x[nrow(x), ]
  f <- function(v) rs_rapi_fmt(v, 1, signe = TRUE)
  if (fr) paste0("En ", rs_mois_libelle(per, "fr"), ", parmi les autres origines africaines, l'écart de prix rendu UE avec la Côte d'Ivoire va de ",
                 f(bas$ecart_ci_pct), " % (", nom(bas$partenaire), ") à ", f(haut$ecart_ci_pct), " % (", nom(haut$partenaire), ").")
  else paste0("In ", rs_mois_libelle(per, "en"), ", among the other African origins, the EU-delivered price gap to Côte d'Ivoire ranges from ",
              f(bas$ecart_ci_pct), "% (", nom(bas$partenaire), ") to ", f(haut$ecart_ci_pct), "% (", nom(haut$partenaire), ").")
}


# ── 11 ter. PRODUCTION FAOSTAT v1 (18/11/2026) ───────────────
# Source : FAOSTAT, domaine QCL (cultures), produit 836 « caoutchouc naturel
# sous formes primaires », éléments 5510 production (t), 5312 superficie
# récoltée (ha), 5412 rendement (kg/ha). Licence CC BY 4.0 (FAO).
# Fichiers en vrac (bulks-faostat.fao.org) : Afrique, Asie, groupes de pays
# (monde, Afrique, Asie). Données annuelles, publiées une fois par an : le
# script 09 ne télécharge que si la date de mise à jour FAO a changé.
# Nature par valeur, d'après le drapeau FAO : A (officiel) et X (organisation
# internationale) -> O ; E (estimé), I (imputé), T (non officiel) -> E ;
# M (manquant) -> valeur non enregistrée.

RS_FAO_PRODUIT <- 836
RS_FAO_ELEMENTS <- c(PROD = 5510, SURF = 5312, REND = 5412)
RS_FAO_UNITES   <- c(PROD = "t", SURF = "ha", REND = "kg/ha")
RS_FAO_ANNEE_MIN <- 2000
RS_FAO_FICHIERS <- c("Production_Crops_Livestock_E_Africa", "Production_Crops_Livestock_E_Asia",
                     "Production_Crops_Livestock_E_All_Area_Groups")
RS_FAO_URL <- "https://bulks-faostat.fao.org/production/%s.zip"
RS_FAO_PAGE <- "https://www.fao.org/faostat/en/#data/QCL"

# code (identifiant RubberSignal), code de pays FAO, noms fr/en, groupe
RS_FAO_PAYS <- data.frame(
  code = c("CI", "GH", "LR", "NG", "CM", "GA", "GW", "GN", "CD", "CG", "CF",
           "TH", "ID", "VN", "CN", "IN", "KH", "MY", "PH", "LA", "MM",
           "WLD", "AFR", "ASI"),
  fao = c(107, 81, 123, 159, 32, 74, 175, 90, 250, 46, 37,
          216, 101, 237, 41, 100, 115, 131, 171, 120, 28,
          5000, 5100, 5300),
  nom_fr = c("Côte d'Ivoire", "Ghana", "Liberia", "Nigeria", "Cameroun", "Gabon", "Guinée-Bissau", "Guinée",
             "RD Congo", "Congo", "Centrafrique",
             "Thaïlande", "Indonésie", "Vietnam", "Chine", "Inde", "Cambodge", "Malaisie", "Philippines", "Laos", "Myanmar",
             "Monde", "Afrique", "Asie"),
  nom_en = c("Côte d'Ivoire", "Ghana", "Liberia", "Nigeria", "Cameroon", "Gabon", "Guinea-Bissau", "Guinea",
             "DR Congo", "Congo", "Central African Republic",
             "Thailand", "Indonesia", "Vietnam", "China", "India", "Cambodia", "Malaysia", "Philippines", "Laos", "Myanmar",
             "World", "Africa", "Asia"),
  groupe = c(rep("afrique", 11), rep("asie", 10), rep("total", 3)),
  stringsAsFactors = FALSE)

rs_fao_id <- function(element, code) paste0("FAO_", element, "_", code)

rs_fao_nature <- function(flag) {
  f <- toupper(ifelse(is.na(flag), "", trimws(flag)))
  ifelse(f %in% c("", "A", "X", "P"), "O", ifelse(f == "M", NA_character_, "E"))
}
RS_FAO_FLAGS <- c(A = "valeur officielle", X = "valeur d'une organisation internationale",
                  E = "valeur estimée", I = "valeur imputée", T = "valeur non officielle", P = "valeur provisoire")

# Lecture d'un fichier FAOSTAT (format large Y2000, Y2000F…) -> format long :
# code, element (PROD/SURF/REND), annee, valeur, flag. Seulement le produit 836
# et les pays de RS_FAO_PAYS ; valeurs « M » ou vides ignorées.
rs_fao_lire <- function(f, annee_min = RS_FAO_ANNEE_MIN) {
  x <- utils::read.csv(f, check.names = FALSE, stringsAsFactors = FALSE, encoding = "UTF-8")
  need <- c("Area Code", "Item Code", "Element Code")
  if (!all(need %in% names(x))) stop("FAOSTAT : colonnes inattendues dans ", basename(f))
  x <- x[x$`Item Code` == RS_FAO_PRODUIT & x$`Element Code` %in% RS_FAO_ELEMENTS & x$`Area Code` %in% RS_FAO_PAYS$fao, , drop = FALSE]
  if (nrow(x) == 0) return(data.frame(code = character(), element = character(), annee = character(),
                                      valeur = numeric(), flag = character(), stringsAsFactors = FALSE))
  ans <- sub("^Y", "", grep("^Y[0-9]{4}$", names(x), value = TRUE))
  ans <- ans[as.integer(ans) >= annee_min]
  out <- do.call(rbind, lapply(ans, function(a) data.frame(
    code = RS_FAO_PAYS$code[match(x$`Area Code`, RS_FAO_PAYS$fao)],
    element = names(RS_FAO_ELEMENTS)[match(x$`Element Code`, RS_FAO_ELEMENTS)],
    annee = a, valeur = suppressWarnings(as.numeric(x[[paste0("Y", a)]])),
    flag = if (paste0("Y", a, "F") %in% names(x)) as.character(x[[paste0("Y", a, "F")]]) else "",
    stringsAsFactors = FALSE)))
  out$flag[is.na(out$flag)] <- ""
  out <- out[is.finite(out$valeur) & !is.na(rs_fao_nature(out$flag)), , drop = FALSE]
  out <- out[!duplicated(out[, c("code", "element", "annee")]), , drop = FALSE]
  rownames(out) <- NULL
  out
}


# ── 12. PRESENTATION ET VALIDATION DE L'EVALUATEUR (16/11/2026) ──
# Fiche de relecture S45/S46 du 09/11/2026, points 4 a 7.

# Nombre entier avec separateur de milliers : espace insecable (fr), virgule (en)
rs_fmt_milliers <- function(x, langue = "fr") {
  v <- suppressWarnings(as.numeric(unlist(x %||% NA)))
  if (length(v) != 1 || !is.finite(v)) return("—")
  formatC(round(v), format = "d", big.mark = if (langue == "fr") " " else ",")
}

# Registre de validation : data/reference/validations.csv
#   annee, semaine, date_validation, evaluateur, decision, commentaire
#   decision : "valide" | "valide_avec_reserves" | "refuse"
# Charte, section 3 : aucune publication n'est dite « validee » sans ligne au registre.
RS_VALIDATION_COLS <- c("annee", "semaine", "date_validation", "evaluateur", "decision", "commentaire")
RS_VALIDATION_DECISIONS <- c("valide", "valide_avec_reserves", "refuse")

rs_validation_lire <- function(f = "data/reference/validations.csv") {
  vide <- as.data.frame(setNames(replicate(length(RS_VALIDATION_COLS), character(), simplify = FALSE),
                                 RS_VALIDATION_COLS), stringsAsFactors = FALSE)
  if (!file.exists(f)) return(vide)
  d <- utils::read.csv(f, colClasses = "character", na.strings = "", encoding = "UTF-8", stringsAsFactors = FALSE)
  if (!all(RS_VALIDATION_COLS %in% names(d))) stop("Validations : colonnes attendues : ", paste(RS_VALIDATION_COLS, collapse = ", "))
  bad <- !d$decision %in% RS_VALIDATION_DECISIONS
  if (any(bad)) stop("Validations : decision inconnue : ", paste(unique(d$decision[bad]), collapse = ", "))
  if (any(is.na(as.Date(d$date_validation, optional = TRUE)))) stop("Validations : date_validation invalide (AAAA-MM-JJ)")
  d[, RS_VALIDATION_COLS, drop = FALSE]
}

# Etat de validation d'une publication (derniere ligne du registre pour la semaine)
rs_validation_etat <- function(reg, semaine, annee) {
  l <- reg[suppressWarnings(as.integer(reg$semaine)) == as.integer(semaine) &
             suppressWarnings(as.integer(reg$annee)) == as.integer(annee), , drop = FALSE]
  if (nrow(l) == 0) return(list(statut = "en_attente", date = NA_character_, evaluateur = NA_character_, commentaire = NA_character_))
  l <- l[nrow(l), ]
  list(statut = l$decision, date = l$date_validation, evaluateur = l$evaluateur, commentaire = l$commentaire)
}

# Mention de pied de rapport : jamais « valide » sans ligne au registre
rs_mention_validation <- function(etat, date_rapport, langue = "fr", evaluateur = "Martial Sahiri") {
  fr <- langue == "fr"
  auto <- if (fr) "Calculs préparés et contrôlés par des outils automatisés, dont des modèles d'IA."
          else "Calculations prepared and checked by automated tools, including AI models."
  d <- function(x) format(as.Date(x), "%d/%m/%Y")
  suite <- switch(etat$statut,
    valide = if (fr) paste0(" Validé par l'évaluateur responsable (", etat$evaluateur %||% evaluateur, ") le ", d(etat$date), ".")
             else paste0(" Validated by the responsible assessor (", etat$evaluateur %||% evaluateur, ") on ", d(etat$date), "."),
    valide_avec_reserves = if (fr) paste0(" Validé avec réserves par l'évaluateur responsable (", etat$evaluateur %||% evaluateur, ") le ", d(etat$date),
                                          if (!is.na(etat$commentaire %||% NA)) paste0(" : ", etat$commentaire) else "", ".")
             else paste0(" Validated with reservations by the responsible assessor (", etat$evaluateur %||% evaluateur, ") on ", d(etat$date), "."),
    refuse = if (fr) paste0(" **Publication refusée par l'évaluateur responsable le ", d(etat$date), " : ne pas utiliser.**")
             else paste0(" **Publication rejected by the responsible assessor on ", d(etat$date), ": do not use.**"),
    if (fr) paste0(" Publication automatique du ", d(date_rapport), ", **en attente de validation** par l'évaluateur responsable (", evaluateur, ").")
    else paste0(" Automatic publication of ", d(date_rapport), ", **pending validation** by the responsible assessor (", evaluateur, ")."))
  paste0(auto, suite)
}

# Note editoriale de la semaine : data/reference/notes_editoriales.csv
#   annee, semaine, date, texte_fr, texte_en. Absente = section non publiee
#   (jamais de texte d'attente dans un rapport).
rs_note_editoriale <- function(semaine, annee, langue = "fr", f = "data/reference/notes_editoriales.csv") {
  if (!file.exists(f)) return(NA_character_)
  d <- utils::read.csv(f, colClasses = "character", na.strings = "", encoding = "UTF-8", stringsAsFactors = FALSE)
  if (!all(c("annee", "semaine", "texte_fr", "texte_en") %in% names(d))) return(NA_character_)
  l <- d[suppressWarnings(as.integer(d$semaine)) == as.integer(semaine) &
           suppressWarnings(as.integer(d$annee)) == as.integer(annee), , drop = FALSE]
  if (nrow(l) == 0) return(NA_character_)
  t <- l[[if (langue == "fr") "texte_fr" else "texte_en"]][nrow(l)]
  if (is.na(t) || !nzchar(trimws(t))) NA_character_ else trimws(t)
}
