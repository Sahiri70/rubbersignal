# Tests testthat : nettoyage B0 (10/12/2026)
#   1. classement EUDR des pays (Règlement d'exécution (UE) 2025/1093, annexe,
#      vérifié sur EUR-Lex le 10/12/2026) : Ghana = risque faible ; Côte d'Ivoire,
#      Liberia, Nigeria, Cameroun = risque standard. Aucun fichier public ne doit
#      dire autre chose ;
#   2. sources APROMAC publiées sous forme de mention publique (média, date, lien,
#      statut de confirmation), jamais le texte de saisie ;
#   3. règle RS_RSCI_EXIGE_CONFIRMATION : un mois non confirmé n'est publié ni en
#      prix ni en RSCI (terminal, catalogue, CSV public) ;
#   4. compatibilité de terminal.json (relu par la note mensuelle) : champs ajoutés
#      seulement.
# Usage (depuis la racine) : Rscript -e "testthat::test_file('tests/test_publication_apromac.R')"
# Hors ligne. Lecture seule des fichiers du dépôt.

library(testthat)
racine <- normalizePath(if (file.exists("scripts/00_regles.R")) "." else "..")
source(file.path(racine, "scripts/00_regles.R"))
source(file.path(racine, "scripts/00_base.R"))
source(file.path(racine, "scripts/00_site.R"))

lire <- function(f) paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
INTERNES <- "source faible|non officielle|a verifier|SOURCE UNIQUE|a confirmer|exception acceptee|regle desormais"

# ── 1. Classement EUDR des pays ─────────────────────────────────────────────
# Une phrase (jusqu'au point ou au point-virgule) qui met le Ghana au niveau
# standard, ou un autre des cinq pays au niveau faible, est fausse.
classement_faux <- function(txt) {
  gh <- "Ghana[^.;\n]{0,120}(risque standard|standard risk|«\\s*standard\\s*»|“standard)"
  au <- "(C[ôo]te d.Ivoire|Liberia|Nigeria|Cameroun|Cameroon)[^.;\n]{0,80}(risque faible|low risk|«\\s*faible\\s*»|“low)"
  grepl(gh, txt, perl = TRUE, ignore.case = TRUE) || grepl(au, txt, perl = TRUE, ignore.case = TRUE)
}

test_that("Classement EUDR : le détecteur reconnaît la phrase fausse et accepte la juste", {
  expect_true(classement_faux("Classement des pays : la Côte d’Ivoire, le Ghana, le Liberia, le Nigeria et le Cameroun sont au niveau « risque standard »."))
  expect_true(classement_faux("Country benchmarking: Côte d’Ivoire, Ghana, Liberia, Nigeria and Cameroon are at “standard risk”."))
  expect_true(classement_faux("Le Nigeria est classé à risque faible."))
  expect_false(classement_faux("Classement des pays : le Ghana est au niveau « risque faible » ; la Côte d’Ivoire, le Liberia, le Nigeria et le Cameroun sont au niveau « risque standard »."))
  expect_false(classement_faux("Country benchmarking: Ghana is at “low risk”; Côte d’Ivoire, Liberia, Nigeria and Cameroon are at “standard risk”."))
  expect_false(classement_faux("Cameroun : faible liquidité sous 500 t."))
})

# Périmètre : site, scripts, rapports hebdomadaires, README. La veille EUDR
# (data/reference/eudr_veille.csv) et les textes de la note relèvent de la note
# mensuelle (validation de l'évaluateur) : contrôlés par tests/test_note.R.
test_that("Classement EUDR : aucun fichier du site, des scripts ou des rapports ne contredit le 2025/1093", {
  f <- c(list.files(file.path(racine, "site"), "\\.(html|js|json)$", recursive = TRUE, full.names = TRUE),
         list.files(file.path(racine, "scripts"), "\\.R$", recursive = TRUE, full.names = TRUE),
         list.files(file.path(racine, "output"), "\\.(md|txt|html)$", recursive = FALSE, full.names = TRUE),
         file.path(racine, "README.md"))
  f <- f[file.exists(f)]
  expect_gt(length(f), 20)
  faux <- f[vapply(f, function(x) classement_faux(lire(x)), logical(1))]
  expect_length(faux, 0)
})

# ── 2. Mention publique des sources APROMAC ─────────────────────────────────
test_that("Mention publique : média, date, seconde source ; aucun commentaire de saisie", {
  s <- rs_apromac_source_publique(
    c("erooamba.com (blog, source faible, non officielle) - a confirmer APROMAC",
      "KOACI, article du 02/11/2026 (SOURCE UNIQUE : exception acceptee par l evaluateur le 29/11/2026 ; regle desormais : 2 sources)",
      "Business & Actuality TV, article du 02/09/2026 (confirme par 7info.ci)",
      "gouv.ci, communique APROMAC (a verifier : une source cite 336)", "", NA),
    c("https://erooamba.com/x", "https://www.koaci.com/y", "https://businessactuality.com/z", "http://non-https.example", NA, NA),
    c("", "2026-11-02", "2026-09-02", "2026-02-03", NA, NA))
  expect_equal(s$media, c("erooamba.com", "KOACI", "Business & Actuality TV", "gouv.ci", "source non précisée", "source non précisée"))
  expect_equal(s$mention[1:4], c("erooamba.com", "KOACI, 02/11/2026", "Business & Actuality TV, 02/09/2026", "gouv.ci, 03/02/2026"))
  expect_equal(s$confirmee_par[3], "7info.ci"); expect_true(is.na(s$confirmee_par[2]))
  expect_equal(s$date[2], "2026-11-02"); expect_true(is.na(s$date[1]))
  expect_true(is.na(s$url[4]))                                   # lien non https : non publié
  expect_false(any(grepl(INTERNES, paste(s$mention, s$media, s$confirmee_par), ignore.case = TRUE)))
  expect_equal(rs_apromac_confirmation_libelle(c("2 sources", "exception documentee", "non confirme", NA), "fr"),
               c("2 sources", "exception documentée", "non confirmé", "non confirmé"))
  expect_equal(rs_apromac_confirmation_libelle("exception documentee", "en"), "documented exception")
  expect_equal(rs_apromac_type_public(c("a confirmer", "carreau usine", NA)), c("type non précisé", "carreau usine", ""))
})

test_that("Mention publique : fichier de saisie réel, propre, sans modifier la colonne source", {
  ap <- rs_apromac_confirmations_lire(file.path(racine, "data/reference/prix_apromac.csv"))
  s <- rs_apromac_source_publique(ap$source, ap$url, ap$date_publication)
  expect_equal(nrow(s), nrow(ap))
  expect_false(any(grepl(INTERNES, paste(s$mention, s$confirmee_par), ignore.case = TRUE)))
  expect_true(all(nzchar(s$media)))
  # chaque mois « 2 sources » cite sa seconde source
  expect_true(all(!is.na(s$confirmee_par[ap$confirmation == "2 sources"])))
})

# ── 3. Règle de confirmation (RSCI et prix APROMAC) ─────────────────────────
base_test <- function() {
  dir <- file.path(tempfile(), "db"); rs_db_init(dir)
  mois <- c("2026-06", "2026-07", "2026-08", "2026-09", "2026-10")
  o <- function(id, p, v) rs_db_obs(id, p, v, paste0(substr(p, 1, 7), "-01"), "2026-11-16")
  rs_db_ajouter(rbind(
    o("BM_TSR20", mois, c(2.25, 2.14, 2.24, 2.41, 2.45)),
    o("BCE_USD_EUR_M", mois, c(1.1518, 1.1680, 1.1593, 1.1513, 1.16)),
    o("RAPI_CI_CIF_USD", mois, c(2.188, 2.208, 2.416, 2.407, 2.4)),
    rs_db_obs("APROMAC", c("2026-07", "2026-08", "2026-09", "2026-10"), c(493, 480, 484, 526), "2026-09-02", "2026-11-16",
              source = c("AIP", "presse auto", "Presse (confirme par Journal B)", "KOACI (SOURCE UNIQUE : exception acceptee)"))), dir)
  dir
}
json_ap <- function() list(meta = list(semaine = 47, annee = 2026),
  prix = list(bord_champ_ci = list(historique = list(
    list(mois = "2026-07", prix_fcfa = 493, type = "carreau usine", source = "AIP", date_publication = "2026-07-03", origine = "saisie"),
    list(mois = "2026-08", prix_fcfa = 480, type = "type non précisé par la source", source = "presse auto", date_publication = NULL, origine = "presse_auto"),
    list(mois = "2026-09", prix_fcfa = 484, type = "carreau usine", source = "Presse", date_publication = "2026-09-02", origine = "saisie"),
    list(mois = "2026-10", prix_fcfa = 526, type = "carreau usine", source = "KOACI", date_publication = "2026-11-02", origine = "saisie")))))
ref_ap <- function() data.frame(
  mois = c("2026-07", "2026-09", "2026-10"), prix_fcfa_kg = c(493, 484, 526), type = "carreau usine",
  source = c("AIP", "Presse, article du 02/09/2026 (confirme par Journal B)",
             "KOACI, article du 02/11/2026 (SOURCE UNIQUE : exception acceptee par l evaluateur le 29/11/2026 ; regle desormais : 2 sources)"),
  url = c("https://www.aip.ci/?p=1", "https://presse.example/sept", "https://www.koaci.com/oct"),
  date_publication = c("2026-07-03", "2026-09-02", "2026-11-02"),
  confirmation = c("non confirme", "2 sources", "exception documentee"), stringsAsFactors = FALSE)
donnees <- function(dir, exige = TRUE) rs_site_donnees(dir, json_ap(), validations = rs_validation_lire(tempfile()),
                                                       apromac_ref = ref_ap(), exige = exige)
par_mois <- function(h) setNames(h, vapply(h, function(x) x$mois, character(1)))

test_that("Réglage unique, TRUE par défaut", {
  expect_true(RS_RSCI_EXIGE_CONFIRMATION)
  expect_match(lire(file.path(racine, "scripts/00_regles.R")), "\nRS_RSCI_EXIGE_CONFIRMATION <- TRUE\n", fixed = TRUE)
  expect_equal(rs_apromac_publiable(c("2 sources", "exception documentee", "non confirme", NA)), c(TRUE, TRUE, FALSE, FALSE))
  expect_equal(rs_apromac_publiable(c("non confirme", NA), exige = FALSE), c(TRUE, TRUE))
})

test_that("Règle : mois non confirmé (ou venu de la seule presse) sans prix ni RSCI ; mois confirmé intact", {
  dir <- base_test(); d <- donnees(dir)
  h <- par_mois(d$rsci$historique)
  expect_equal(names(h), c("2026-07", "2026-08", "2026-09", "2026-10"))
  for (m in c("2026-07", "2026-08")) {
    x <- h[[m]]
    expect_false(x$publie, info = m); expect_equal(x$confirmation, "non confirme", info = m)
    expect_true(is.na(x$apromac_fcfa) && is.na(x$rsci_pct) && is.na(x$prix_sec_usd) && is.na(x$ecart_pts), info = m)
    expect_true(is.finite(x$tsr20_ref) && is.finite(x$part_officielle_pct), info = m)   # données non APROMAC conservées
  }
  s <- h[["2026-09"]]
  expect_true(s$publie); expect_equal(s$confirmation, "2 sources"); expect_equal(s$apromac_fcfa, 484)
  expect_equal(s$rsci_pct, rs_calcul_rsci(484, 655.957 / 1.1593, 2.24, "2026-09", 0.60)$rsci_pct)
  expect_equal(s$source, "Presse, 02/09/2026"); expect_equal(s$source_confirmee_par, "Journal B")
  expect_equal(s$source_url, "https://presse.example/sept"); expect_equal(s$source_date, "2026-09-02")
  o <- h[["2026-10"]]
  expect_true(o$publie); expect_equal(o$confirmation, "exception documentee"); expect_equal(o$source, "KOACI, 02/11/2026")
  expect_equal(unlist(d$rsci$mois_non_confirmes), c("2026-07", "2026-08")); expect_true(d$rsci$exige_confirmation)
  # Catalogue : APROMAC ne compte que les mois publiés
  ca <- Filter(function(s) s$serie_id == "APROMAC", d$catalogue)[[1]]
  expect_equal(ca$n, 2); expect_equal(ca$derniere_date, "2026-10"); expect_equal(ca$derniere_valeur, 526)
})

test_that("Règle désactivée (exige = FALSE) : tous les mois saisis publiés, statut toujours affiché", {
  dir <- base_test(); h <- par_mois(donnees(dir, exige = FALSE)$rsci$historique)
  expect_true(all(vapply(h, function(x) isTRUE(x$publie) && is.finite(x$rsci_pct), logical(1))))
  expect_equal(h[["2026-07"]]$confirmation, "non confirme"); expect_equal(h[["2026-07"]]$apromac_fcfa, 493)
})

test_that("Échec bruyant : fichier de saisie absent, sans colonne confirmation, valeur inconnue, mois en double", {
  dir <- base_test()
  expect_error(rs_site_donnees(dir, json_ap(), validations = rs_validation_lire(tempfile()), apromac_ref = tempfile()), "introuvable")
  expect_error(rs_site_rsci_historique(data.frame(mois = "2026-09", prix_fcfa = 484, type = "", source = "", date_publication = NA, origine = "saisie"),
                                       rs_db_lire_obs(dir), ref = NULL), "requis")
  f <- tempfile(fileext = ".csv"); r <- ref_ap()
  utils::write.csv(r[, setdiff(names(r), "confirmation")], f, row.names = FALSE)
  expect_error(rs_apromac_confirmations_lire(f), "confirmation")
  r2 <- r; r2$confirmation[1] <- "confirme"; utils::write.csv(r2, f, row.names = FALSE)
  expect_error(rs_apromac_confirmations_lire(f), "inconnue")
  utils::write.csv(rbind(r, r[1, ]), f, row.names = FALSE)
  expect_error(rs_apromac_confirmations_lire(f), "double")
})

test_that("Fichiers publics écrits : JSON null pour les mois non confirmés, CSV masqué et sources propres", {
  dir <- base_test(); d <- donnees(dir)
  out <- file.path(tempfile(), "site"); rs_site_ecrire(d, out, dir)
  j <- jsonlite::fromJSON(file.path(out, "terminal.json"), simplifyVector = FALSE)
  h <- par_mois(j$rsci$historique)
  expect_null(h[["2026-07"]]$rsci_pct); expect_null(h[["2026-07"]]$apromac_fcfa)
  expect_equal(h[["2026-09"]]$rsci_pct, d$rsci$historique[[3]]$rsci_pct)
  o <- utils::read.csv(file.path(out, "observations_publiques.csv"), stringsAsFactors = FALSE)
  a <- o[o$serie_id == "APROMAC", ]; a <- a[order(a$date_valeur), ]
  expect_equal(a$date_valeur, c("2026-07", "2026-08", "2026-09", "2026-10"))
  expect_equal(is.na(a$valeur), c(TRUE, TRUE, FALSE, FALSE))
  expect_equal(a$statut_qc, c("non_confirme", "non_confirme", "ok", "ok"))
  expect_equal(a$source[3], "Presse, 02/09/2026 ; confirmé par Journal B ; confirmation : 2 sources")
  expect_equal(a$source[4], "KOACI, 02/11/2026 ; confirmation : exception documentée")
  for (f in c("terminal.json", "terminal.js", "observations_publiques.csv"))
    expect_false(grepl(INTERNES, lire(file.path(out, f)), ignore.case = TRUE), info = f)
})

# ── 4. Compatibilité de terminal.json (relu par 10_note_mensuelle.R) ─────────
test_that("Compatibilité : chaque ligne RSCI garde tous ses champs d'avant (ajouts seulement)", {
  dir <- base_test(); d <- donnees(dir)
  avant <- c("mois", "apromac_fcfa", "type", "source", "date_publication", "origine", "source_faible", "ref_mois",
             "tsr20_ref", "taux_usd_eur", "taux_secondaire", "prix_sec_usd", "rsci_pct", "part_officielle_pct", "ecart_pts")
  ajouts <- c("confirmation", "publie", "source_media", "source_confirmee_par", "source_date", "source_url")
  for (x in d$rsci$historique) expect_true(all(c(avant, ajouts) %in% names(x)), info = x$mois)
  expect_true(all(c("version", "drc", "historique") %in% names(d$rsci)))
})

# ── Données réelles du dépôt (lecture seule) : RSCI de novembre inchangé ─────
test_that("Données réelles : RSCI de novembre 2026 = 64,5 % ; tout mois « non confirme » sans valeur", {
  f_json <- file.path(racine, "data/processed/rubbersignal_S50_2026.json")
  skip_if_not(file.exists(f_json) && file.exists(file.path(racine, "data/db/observations.csv")), "données S50 absentes")
  ref <- rs_apromac_confirmations_lire(file.path(racine, "data/reference/prix_apromac.csv"))
  d <- rs_site_donnees(file.path(racine, "data/db"), jsonlite::fromJSON(f_json, simplifyVector = FALSE),
                       validations = rs_validation_lire(tempfile()), apromac_ref = ref)
  h <- par_mois(d$rsci$historique)
  expect_equal(h[["2026-11"]]$rsci_pct, 64.5); expect_true(h[["2026-11"]]$publie)
  nc <- ref$mois[ref$confirmation == "non confirme"]
  for (m in intersect(nc, names(h))) expect_true(is.na(h[[m]]$rsci_pct) && is.na(h[[m]]$apromac_fcfa), info = m)
  for (m in intersect(ref$mois[ref$confirmation != "non confirme"], names(h))) expect_true(is.finite(h[[m]]$rsci_pct), info = m)
  txt <- jsonlite::toJSON(d$rsci, auto_unbox = TRUE, na = "null", null = "null")
  expect_false(grepl(INTERNES, txt, ignore.case = TRUE))
})

# ── Terminal (JS et page) : même règle à l'affichage ─────────────────────────
test_that("Terminal : valeurs tracées seulement si publiées, plus de texte de saisie affiché", {
  js <- lire(file.path(racine, "site/assets/rs-terminal.js"))
  expect_match(js, "publie(by[p]) ? by[p].rsci_pct : null", fixed = TRUE)
  expect_match(js, "publie(by[p]) ? by[p].apromac_fcfa : null", fixed = TRUE)
  expect_match(js, "r.publie !== false", fixed = TRUE)
  expect_match(lire(file.path(racine, "site/assets/rs-charts.js")), "o.gapLabel", fixed = TRUE)
  h <- lire(file.path(racine, "site/terminal.html"))
  expect_false(grepl("viennent d'une source non officielle", h, fixed = TRUE))
  expect_match(h, "confirmé par deux sources indépendantes", fixed = TRUE)
  m <- lire(file.path(racine, "site/methode.html"))
  expect_match(m, "RSCI v2.1, règle de publication</span><span lang=\"en\">RSCI v2.1, publication rule</span></td><td class=\"l\">2026-12-10", fixed = TRUE)
})
