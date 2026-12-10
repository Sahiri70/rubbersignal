# Tests testthat : note mensuelle (scripts/10_note_mensuelle.R).
# Usage (depuis la racine) : Rscript -e "testthat::test_file('tests/test_note.R')"
# Hors ligne : relit les données publiques du site déjà présentes dans le dépôt.
# Les tests du garde-fou s'exécutent sur une COPIE temporaire du dépôt : rien n'est
# écrit dans site/notes ni dans output/notes du vrai dépôt.

library(testthat)
racine <- normalizePath(if (file.exists("scripts/00_regles.R")) "." else "..")
source(file.path(racine, "scripts/10_note_mensuelle.R"))
d <- nm_charger(racine)
DATE_T <- as.Date("2026-12-15")

ACTEURS <- "Firestone|SAPH|HEVECAM|SIFCA|Bridgestone|Michelin|Olam"
LICENCE <- "SGX|SICOM|MRB|IndexMundi|LGM|Lewis|JPX|TOCOM|SHFE|RTAE|\\b[Rr][Tt][Aa][Ss]\\b"
sans_data <- function(h) gsub("data:image/[a-z]+;base64,[A-Za-z0-9+/=]+", "", h)     # l'image codée contient des lettres au hasard
page <- function(h, k) regmatches(h, gregexpr('<section class="page">.*?</section>', h))[[1]][k]
texte <- function(h) gsub("<[^>]+>", " ", sans_data(h))
html <- function(x = d, lg = "fr", dt = DATE_T) suppressMessages(nm_html(x, 0, lg, dt))

# Copie minimale du dépôt pour exécuter le générateur sans toucher au vrai dépôt
copie_depot <- function(statut_textes = "valide", validations = NULL) {
  tmp <- file.path(tempfile("rs_note_"), "depot")
  f <- c("scripts/10_note_mensuelle.R", "site/data/terminal.json", "site/data/eudr_bassins.js",
         "data/reference/prix_apromac.csv", "data/reference/note_mensuelle.csv", "data/reference/eudr_veille.csv",
         "data/reference/zones_satellite.csv")
  for (x in f) { dir.create(dirname(file.path(tmp, x)), recursive = TRUE, showWarnings = FALSE); file.copy(file.path(racine, x), file.path(tmp, x)) }
  dir.create(file.path(tmp, "site/assets/sat"), recursive = TRUE)
  file.copy(list.files(file.path(racine, "site/assets/sat"), "_eudr\\.jpg$", full.names = TRUE), file.path(tmp, "site/assets/sat"))
  tx <- utils::read.csv(file.path(tmp, "data/reference/note_mensuelle.csv"), stringsAsFactors = FALSE, encoding = "UTF-8")
  tx$statut <- statut_textes
  utils::write.csv(tx, file.path(tmp, "data/reference/note_mensuelle.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  ve <- utils::read.csv(file.path(tmp, "data/reference/eudr_veille.csv"), stringsAsFactors = FALSE, encoding = "UTF-8")
  ve$statut <- "valide"
  utils::write.csv(ve, file.path(tmp, "data/reference/eudr_veille.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  ecrire_validations(tmp, validations)
  tmp
}
ecrire_validations <- function(tmp, lignes = NULL) {
  v <- data.frame(annee = character(), semaine = character(), date_validation = character(), evaluateur = character(),
                  decision = character(), commentaire = character())
  if (!is.null(lignes)) v <- rbind(v, lignes)
  utils::write.csv(v, file.path(tmp, "data/reference/validations.csv"), row.names = FALSE, fileEncoding = "UTF-8")
}
ligne_note <- function(decision = "valide", date = "2026-12-12")
  data.frame(annee = "2026", semaine = "0", date_validation = date, evaluateur = "Martial Sahiri", decision = decision,
             commentaire = "note n0 : textes, veille, données S51")

test_that("formats français et anglais, dates anglaises sans locale française", {
  expect_equal(nm_num(1234.5, 1, "fr"), "1 234,5")                              # espace fine insécable
  expect_equal(nm_num(1234.5, 1, "en"), "1,234.5")
  expect_equal(nm_pct(-9.45, 1, "fr"), "−9,4 %")                           # vrai signe moins, espace insécable
  expect_equal(nm_pct(0.68, 1, "en", signe = TRUE), "+0.7%")
  expect_equal(nm_mois("2026-09", "fr"), "septembre 2026")
  expect_equal(nm_mois("2026-09", "en"), "September 2026")
  expect_equal(nm_date("2026-12-30", "en"), "30 December 2026")
  expect_equal(nm_date("2026-12-02", "fr"), "02/12/2026")
  expect_equal(nm_date_longue("2026-12-30", "fr"), "30 décembre 2026")
  expect_equal(nm_periode("2026-04", "2026-09", "fr"), "avril – septembre 2026")
  expect_equal(nm_periode("2025-02", "2026-09", "en"), "February 2025 – September 2026")
  expect_equal(nm_liste_mois(c("2026-08", "2025-12", "2026-01"), "fr"), "décembre 2025 ; janvier, août 2026")
  en <- texte(html(d, "en"))
  expect_false(grepl("[0-9]{1,2} (janv|févr|mars|avr|mai|juin|juil|août|sept|oct|nov|déc)\\.? [0-9]{4}", en))
  expect_match(en, nm_date(d$t$rapi$maj_eurostat, "en"), fixed = TRUE)
})

test_that("textes : chaque bloc existe dans les deux langues et tous les repères sont remplacés", {
  for (lg in c("fr", "en")) {
    v <- nm_valeurs(d, lg, DATE_T)
    for (b in c(paste0("synthese_", 1:5), "lecture_prix", "lecture_eudr")) {
      s <- nm_texte(d, 0, lg, b, v)
      expect_false(grepl("\\{[a-z_0-9]+\\}", s), info = paste(lg, b))
      expect_gt(nchar(s), 40)
    }
  }
  bad <- d; bad$tx$texte[1] <- "Valeur {inconnue}"
  expect_error(nm_texte(bad, 0, bad$tx$langue[1], bad$tx$bloc[1], nm_valeurs(bad, bad$tx$langue[1])), "repère non remplacé")
})

test_that("repères : anciens conservés, nouveaux calculés depuis les données", {
  v <- nm_valeurs(d, "fr", DATE_T)
  anciens <- c("mois_dernier", "ci_eur", "asie_eur", "decote_abs", "decote", "decote_min", "decote_max", "decote_moy12", "valeur_point",
               "vol_12m", "valeur_12m", "part_ci_afrique", "phrase_afrique", "harbel_pct", "apromac_mois", "apromac_prix", "periode_12")
  nouveaux <- c("hevea_nouveau_min_ha", "hevea_nouveau_max_ha", "periode_part_ci", "part_ci", "valeur_point_meur", "echeance_eudr_grandes",
                "zone_perte_max", "zone_perte_max_pct", "n_zones", "annees_pertes", "n_origines_afrique", "maj_eurostat", "apromac_date")
  expect_true(all(c(anciens, nouveaux) %in% names(v)), info = paste(setdiff(c(anciens, nouveaux), names(v)), collapse = ", "))
  expect_false("lecture_rsci" %in% names(v))                                       # phrase rédigée, pas un repère
  r <- d$t$rapi$mois; r12 <- r[(length(r) - 11):length(r)]
  asie <- sum(vapply(r12, function(m) m$vol_t * 1000 * m$asie_eur, 0)) / 100
  expect_equal(v$valeur_point_meur, nm_num(asie / 1e6, 1, "fr"))                   # au composite Asie (définition de l'écart)
  expect_equal(v$valeur_point, paste0(nm_num(asie / 1e6, 1, "fr"), " M€"))
  hn <- vapply(d$e$bassins, function(b) b$hevea_nouveau_sur_foret_2020_ha, 0)
  expect_equal(v$hevea_nouveau_min_ha, nm_num(min(hn), 1, "fr")); expect_equal(v$hevea_nouveau_max_ha, nm_num(max(hn), 1, "fr"))
  expect_equal(v$periode_part_ci, nm_periode(d$t$afrique$debut, d$t$afrique$fin, "fr"))
  ech <- d$ve$date[d$ve$type == "echeance" & grepl("grandes", d$ve$texte_fr)]
  expect_equal(v$echeance_eudr_grandes, nm_date_longue(min(ech), "fr"))
  # échéance absente de la veille : le repère disparaît, et son usage arrête la note
  sans <- d; sans$ve <- sans$ve[sans$ve$type != "echeance", ]
  expect_false("echeance_eudr_grandes" %in% names(nm_valeurs(sans, "fr", DATE_T)))
  sans$tx$texte[sans$tx$langue == "fr" & sans$tx$bloc == "synthese_5"] <- "Échéance : {echeance_eudr_grandes}."
  expect_error(nm_texte(sans, 0, "fr", "synthese_5", nm_valeurs(sans, "fr", DATE_T)), "repère non remplacé")
})

test_that("note : 6 pages, non indexée, sans ressource externe, bandeau tant que la note n'est pas publiable", {
  for (lg in c("fr", "en")) {
    h <- html(d, lg)
    expect_equal(lengths(regmatches(h, gregexpr('<section class="page">', h, fixed = TRUE))), 6)
    expect_match(h, 'name="robots" content="noindex, nofollow"', fixed = TRUE)
    expect_false(grepl('src="https?://|href="https?://[^"]*\\.css|<script', h))       # aucune ressource externe
    expect_match(h, "contact@rubbersignal.com", fixed = TRUE)
    expect_false(grepl("gmail", h, ignore.case = TRUE))
    if (!nm_publiable(d, 0)) expect_match(h, 'class="projet"', fixed = TRUE)
  }
  ok <- d; ok$tx$statut <- "valide"; ok$ve$statut <- "valide"; ok$val <- ok$val[0, ]
  expect_match(html(ok), 'class="projet"', fixed = TRUE)                              # textes validés mais registre vide : PROJET
  ok$val <- ligne_note()
  h <- html(ok)
  expect_false(grepl('class="projet"', h, fixed = TRUE))
  expect_match(h, "validée le 12/12/2026", fixed = TRUE)
})

test_that("page entière : aucune cotation sous licence, aucun nom d'acteur, pas de rubrique Actualités", {
  expect_true(grepl(LICENCE, "cotation JPX") && grepl(LICENCE, "rtas.sg") && grepl(LICENCE, "RTAE") && grepl(LICENCE, "SHFE") && grepl(LICENCE, "TOCOM"))
  expect_false(grepl(LICENCE, "cartes, certes, partage"))
  for (lg in c("fr", "en")) {
    h <- sans_data(html(d, lg))
    expect_false(grepl(LICENCE, h), info = lg)
    expect_false(grepl(ACTEURS, h, ignore.case = TRUE), info = lg)                   # toute la page, pas seulement le tableau EUDR
    expect_false(grepl("Actualités|News of the month|class=\"actu\"", h), info = lg)
  }
  # un titre d'actualité nommant un acteur dans les données ne peut plus atteindre la note
  pi <- d; pi$t$actualites$articles <- list(list(titre = "Olam : plantations d'hévéas", source = "X", date = "2026-12-07"))
  expect_false(grepl(ACTEURS, sans_data(html(pi)), ignore.case = TRUE))
  x <- nm_excel_feuilles(d, 0, DATE_T)
  tout <- paste(unlist(lapply(x, function(f) c(names(f), unlist(lapply(f, as.character))))), collapse = " ")
  expect_false(grepl(LICENCE, tout)); expect_false(grepl(ACTEURS, tout, ignore.case = TRUE))
})

test_that("fiche complète : période, date de source, nature, dernière valeur disponible, mois révisés", {
  h <- html(d, "fr"); p1 <- texte(page(h, 1)); p2 <- texte(page(h, 2))
  maj <- nm_date(d$t$rapi$maj_eurostat, "fr"); mois <- nm_mois(d$t$rapi$mois[[length(d$t$rapi$mois)]]$p, "fr")
  expect_match(p1, paste0("mise à jour du ", maj), fixed = TRUE)
  expect_match(p1, paste0("Dernière valeur disponible des douanes : ", mois), fixed = TRUE)
  expect_match(p1, paste("écart Côte d’Ivoire / Asie,", mois), fixed = TRUE)
  expect_match(p1, paste("prix du caoutchouc ivoirien rendu UE,", mois), fixed = TRUE)
  expect_match(p1, nm_date(d$e$date_calcul, "fr"), fixed = TRUE)
  expect_match(p1, "E · ", fixed = TRUE); expect_match(p1, "T · ", fixed = TRUE)
  expect_false(grepl("la plus exposée", h, fixed = TRUE))
  # codes de nature alignés sur methode.html §1
  expect_match(h, "T = transaction", fixed = TRUE); expect_match(h, "O = publication officielle", fixed = TRUE)
  expect_false(grepl("relevé de presse confirmé|O = observée", h))
  # mois révisés et nombre réel de mois du graphique
  r <- d$t$rapi$mois; dern <- r[max(1, length(r) - 23):length(r)]
  rev <- vapply(dern, function(m) m$p, "")[vapply(dern, function(m) isTRUE(m$revise), FALSE)]
  if (length(rev)) expect_match(p2, nm_liste_mois(rev, "fr"), fixed = TRUE)
  expect_match(p2, sprintf("(%d mois)", length(dern)), fixed = TRUE)
  expect_match(p2, "moyenne simple (non pondérée)", fixed = TRUE)
  expect_match(p2, "composite Asie", fixed = TRUE)
  # année FAO et versions de méthode lues dans les données
  x <- d; x$t$production$annee <- "2025"; x$t$meta$versions_methode$rsci <- "RSCI v9"
  hx <- html(x)
  expect_match(hx, "Production 2025", fixed = TRUE); expect_match(hx, "RSCI v9", fixed = TRUE)
  expect_false(grepl("Production 2024", hx, fixed = TRUE))
  en <- texte(html(d, "en"))
  expect_match(en, "simple (unweighted) mean", fixed = TRUE)
})

test_that("page 3 : TSNR défini, période de la part CI, liquidité = mention et non retrait", {
  h <- texte(page(html(d, "fr"), 3))
  expect_match(h, "TSNR : caoutchouc naturel techniquement spécifié", fixed = TRUE)
  expect_match(h, nm_periode(d$t$afrique$debut, d$t$afrique$fin, "fr"), fixed = TRUE)
  expect_match(h, sprintf("%d origines africaines suivies", length(d$t$afrique$origines)), fixed = TRUE)
  expect_false(grepl("n’est publié pour une origine qu’au-delà", h, fixed = TRUE))
  expect_match(h, "restent inclus dans les totaux", fixed = TRUE)
  for (x in d$t$afrique$origines) for (m in x$mois)
    if (isTRUE(m$faible_liquidite) && m$p >= d$t$afrique$debut && m$p <= d$t$afrique$fin)
      expect_match(h, sprintf("%s %s (%s t)", nm_apos(x$nom_fr), nm_mois(m$p, "fr"), nm_num(m$vol_t, 0, "fr")), fixed = TRUE)
})

test_that("page 4 : noms de zones lus dans les données, attribution de l'image", {
  h <- html(d, "fr")
  expect_match(texte(page(h, 4)), d$e$sources$image, fixed = TRUE)
  b <- d$e$bassins[[1]]; b$id <- "zone_test"; b$nom_fr <- "Zoneville (Ghana)"; b$nom_en <- "Zoneville (Ghana)"
  x <- d; x$e$bassins <- c(x$e$bassins, list(b))
  expect_match(html(x), "Zoneville (Ghana)", fixed = TRUE)                           # une zone ajoutée ne plante pas
  b$nom_fr <- NULL; b$nom_en <- NULL; x$e$bassins <- c(d$e$bassins, list(b))
  expect_error(html(x), "nom de la zone EUDR introuvable")                            # jamais de nom inventé
  expect_equal(nm_zone_nom(d, list(id = "harbel"), "fr"), "Harbel (Liberia)")         # localité seulement, jamais l'exploitant
})

test_that("APROMAC : seuls les mois confirmés ont un chiffre, chaque absence porte son mois, fenêtre au mois de la note", {
  fe <- nm_apromac_fenetre(d, DATE_T)
  expect_equal(nrow(fe), 12); expect_equal(fe$mois[12], "2026-12")
  h <- html(d, "fr"); p5 <- page(h, 5)
  svg <- regmatches(p5, regexpr("<svg.*?</svg>", p5))
  nb <- gsub("[^0-9]", "", unlist(regmatches(svg, gregexpr(">[0-9 ]+<", svg))))
  expect_setequal(as.numeric(nb), fe$prix[fe$statut == "publie"])                     # aucun prix non confirmé dans le graphique
  for (m in fe$mois) expect_match(svg, nm_mois_court(m, "fr"), fixed = TRUE)          # 12 mois étiquetés, absents compris
  expect_equal(lengths(regmatches(svg, gregexpr("confirmé</tspan>", svg))), sum(fe$statut == "non_confirme"))
  expect_equal(lengths(regmatches(svg, gregexpr(">n.d.<", svg, fixed = TRUE))), sum(fe$statut == "absent"))
  t5 <- texte(p5)
  if (any(fe$statut == "non_confirme")) expect_match(t5, nm_liste_mois(fe$mois[fe$statut == "non_confirme"], "fr"), fixed = TRUE)
  if (any(fe$statut == "absent")) expect_match(t5, nm_liste_mois(fe$mois[fe$statut == "absent"], "fr"), fixed = TRUE)
  expect_false(grepl("deux sources exigées", h, fixed = TRUE))
  expect_match(t5, "confirmé par deux sources indépendantes", fixed = TRUE)
  if (!is.na(r <- nm_apromac_rupture(d)) && r %in% fe$mois) expect_match(svg, 'class="rupture"', fixed = TRUE)
  # un prix non confirmé n'apparaît nulle part ; confirmé, il apparaît
  x <- d; x$ap <- rbind(x$ap, transform(x$ap[nrow(x$ap), ], mois = "2026-12", prix_fcfa_kg = 999, confirmation = "non confirme"))
  expect_false(grepl("999", texte(html(x)), fixed = TRUE))
  x$ap$confirmation[x$ap$mois == "2026-12"] <- "2 sources"
  expect_match(texte(page(html(x), 5)), "999", fixed = TRUE)
  # le RSCI n'utilise qu'un mois confirmé
  expect_true(nm_rsci_dernier(d, DATE_T)$mois %in% d$ap$mois[d$ap$confirmation != "non confirme"])
})

test_that("prix_apromac.csv : colonne confirmation honnête, contrôlée au chargement", {
  ap <- d$ap
  expect_true(all(ap$confirmation %in% NM_CONFIRMATIONS))
  expect_true(all(grepl("confirme par|\\+", ap$source[ap$confirmation == "2 sources"])))   # 2 sources = la seconde est citée
  expect_equal(ap$mois[ap$confirmation == "exception documentee"], "2026-10")
  expect_true(all(ap$confirmation[grepl("source faible|a verifier|a confirmer", paste(ap$source, ap$type))] == "non confirme"))
  tmp <- copie_depot()
  f <- file.path(tmp, "data/reference/prix_apromac.csv"); a <- utils::read.csv(f, stringsAsFactors = FALSE)
  utils::write.csv(a[, setdiff(names(a), "confirmation")], f, row.names = FALSE)
  expect_error(nm_charger(tmp), "confirmation")
  a$confirmation[1] <- "presque"; utils::write.csv(a, f, row.names = FALSE)
  expect_error(nm_charger(tmp), "confirmation inconnue")
})

test_that("Excel : RSCI, FAOSTAT, Afrique mensuel, fiches par feuille, mois APROMAC absents, sans commentaire interne", {
  x <- nm_excel_feuilles(d, 0, DATE_T)
  expect_true(all(c("Lisez_moi", "Fiches", "RAPI_CI", "RAPI_Afrique", "Afrique_mensuel", "Valeurs_derivees", "EUDR", "APROMAC", "RSCI", "FAOSTAT") %in% names(x)))
  expect_true(all(setdiff(names(x), c("Lisez_moi", "Fiches")) %in% x$Fiches$feuille))
  expect_true(all(c("periode", "unite", "nature", "source", "date_source", "version") %in% names(x$Fiches)))
  expect_false(any(is.na(as.matrix(x$Fiches)) | as.matrix(x$Fiches) == ""))
  expect_true("ecart_ci_mois_dernier_pct" %in% names(x$RAPI_Afrique)); expect_true("ecart_ci_pct" %in% names(x$Afrique_mensuel))
  fe <- nm_apromac_fenetre(d, DATE_T)
  expect_true(all(is.na(x$APROMAC$prix_fcfa_kg[fe$statut != "publie"])))
  expect_true(all(x$RSCI$mois %in% d$ap$mois[d$ap$confirmation != "non confirme"]))
  manq <- fe$mois[fe$statut != "publie"]
  if (length(manq)) expect_true(all(vapply(manq, function(m) grepl(m, paste(x$Lisez_moi$information, collapse = " ")), FALSE)))
  tout <- paste(unlist(lapply(x, function(f) unlist(lapply(f, as.character)))), collapse = " ")
  expect_false(grepl("a verifier|source faible|a confirmer|SOURCE UNIQUE|non officielle|erooamba", tout, ignore.case = TRUE))
  expect_match(x$Valeurs_derivees$definition[1], "composite Asie", fixed = TRUE)
})

test_that("rubrique EUDR ce mois-ci : échéances à venir, chaque entrée sourcée en https", {
  expect_true(all(grepl("^https://", d$ve$url)))
  expect_true(all(nzchar(d$ve$texte_fr) & nzchar(d$ve$texte_en) & nzchar(d$ve$source)))
  expect_true(all(d$ve$type %in% c("echeance", "consigne", "classement")))
  h <- html(d, "fr")
  expect_match(h, "EUDR ce mois-ci", fixed = TRUE)
  expect_match(h, "30/12/2026", fixed = TRUE)
  expect_match(html(d, "en"), "30 December 2026", fixed = TRUE)
  h2 <- html(d, "fr", as.Date("2027-01-15"))                                          # échéance passée : retirée des « Échéances »
  ech <- regmatches(h2, regexpr("Échéances</h3><ul class=\"veille\">.*?</ul>", h2))
  expect_false(grepl("30/12/2026", ech))
  ok <- d; ok$tx$statut <- "valide"; ok$ve$statut <- "projet"
  expect_false(nm_statut_valide(ok, 0))                                               # la veille compte aussi dans la validation
})

test_that("garde-fou : statut, registre des validations", {
  ok <- d; ok$tx$statut <- "valide"; ok$ve$statut <- "valide"
  expect_false(nm_statut_valide(ok, 1))                                               # aucun texte pour ce numéro : jamais valide
  ok$val <- ok$val[0, ]
  expect_false(nm_publiable(ok, 0))
  ok$val <- ligne_note(); expect_true(nm_publiable(ok, 0))
  ok$val <- rbind(ligne_note(), ligne_note("refuse", "2026-12-13")); expect_false(nm_publiable(ok, 0))   # la dernière ligne compte
  ok$val <- transform(ligne_note(), commentaire = "note n1 : textes"); expect_false(nm_publiable(ok, 0))  # autre numéro
  ok$val <- transform(ligne_note(), commentaire = "note n°0 : textes"); expect_true(nm_publiable(ok, 0))
  ok$val <- transform(ligne_note(), commentaire = "note n10 : textes"); expect_false(nm_publiable(ok, 1))
})

test_that("garde-fou : exécution réelle sur une copie du dépôt (projet, publication, retrait)", {
  skip_if_not_installed("openxlsx")
  tmp <- copie_depot("valide")                                                        # textes validés, registre vide
  g <- suppressMessages(nm_generer(0, tmp, date_note = DATE_T))
  expect_false(g$publiable)
  expect_true(all(file.exists(file.path(tmp, "output/notes/n0_projet", c("fr.html", "en.html", "RubberSignal_note_n0_donnees.xlsx")))))
  expect_false(dir.exists(file.path(tmp, "site/notes/n0")))
  expect_false(file.exists(file.path(tmp, "output/notes/RubberSignal_note_n0_donnees.xlsx")))
  ecrire_validations(tmp, ligne_note())                                               # ligne au registre : publication
  g <- suppressMessages(nm_generer(0, tmp, date_note = DATE_T))
  expect_true(g$publiable)
  expect_true(all(file.exists(file.path(tmp, "site/notes/n0", c("fr.html", "en.html")))))
  expect_true(file.exists(file.path(tmp, "output/notes/RubberSignal_note_n0_donnees.xlsx")))
  expect_false(grepl('class="projet"', paste(readLines(file.path(tmp, "site/notes/n0/fr.html"), warn = FALSE, encoding = "UTF-8"), collapse = ""), fixed = TRUE))
  x <- openxlsx::read.xlsx(file.path(tmp, "output/notes/RubberSignal_note_n0_donnees.xlsx"), sheet = "APROMAC")
  expect_true(all(is.na(x$prix_fcfa_kg[!grepl("^publie$", x$statut)])))
  tx <- utils::read.csv(file.path(tmp, "data/reference/note_mensuelle.csv"), stringsAsFactors = FALSE, encoding = "UTF-8")
  tx$statut[1] <- "projet"                                                            # la note repasse en projet : retrait du site
  utils::write.csv(tx, file.path(tmp, "data/reference/note_mensuelle.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  g <- suppressMessages(nm_generer(0, tmp, date_note = DATE_T))
  expect_false(g$publiable)
  expect_false(dir.exists(file.path(tmp, "site/notes/n0")))
  expect_true(file.exists(file.path(g$retrait, "fr.html")))                          # déplacé, pas effacé
  expect_match(g$retrait, "output/notes/retraits/n0_", fixed = TRUE)
  # ligne de commande, comme Martial la lance
  tmp2 <- copie_depot("valide")
  old <- setwd(tmp2); on.exit(setwd(old), add = TRUE)
  out <- system2(file.path(R.home("bin"), "Rscript"), c("scripts/10_note_mensuelle.R", "0"), stdout = TRUE, stderr = TRUE)
  setwd(old)
  expect_null(attr(out, "status"))
  expect_true(any(grepl("PROJET", out)))
  expect_true(file.exists(file.path(tmp2, "output/notes/n0_projet/fr.html")))
  expect_false(dir.exists(file.path(tmp2, "site/notes")))
})

test_that("journal des versions, .gitignore", {
  m <- paste(readLines(file.path(racine, "site/methode.html"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect_match(m, '<span lang="fr">Note mensuelle v1</span><span lang="en">Monthly note v1</span></td><td class="l">2026-12-10', fixed = TRUE)
  for (s in c("valeur d'un point d'écart</strong> = 1 % du composite Asie", "part de la Côte d'Ivoire</strong>", "cinq origines africaines suivies",
              "moyenne simple (non pondérée)", "value of one point of gap</strong> = 1% of the Asian composite", "simple (unweighted) mean"))
    expect_match(m, s, fixed = TRUE)
  expect_match(m, NM_VERSION, fixed = TRUE)
  g <- readLines(file.path(racine, ".gitignore"))
  expect_true("output/notes/" %in% trimws(g))
})
