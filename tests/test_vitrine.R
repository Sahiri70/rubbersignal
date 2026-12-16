# Tests testthat : vitrine, option B (16/12/2026).
# Décision : le site garde ses graphiques, ses tableaux et le JSON du terminal ;
# le CSV complet de la base (site/data/observations_publiques.csv) n'est plus
# publié. Garde-fou :
#   1. aucune page ni script du site ne renvoie vers ce CSV, ni vers un CSV ;
#   2. le générateur (00_site.R, script 08) ne l'écrit plus ;
#   3. les textes publics qui parlaient de « données téléchargeables » sont
#      remplacés, en français et en anglais ;
#   4. le catalogue public ne renvoie plus vers un fichier du dépôt
#      (data/reference/prix_apromac.csv deviendra privé à la bascule).
# Usage (depuis la racine) : Rscript -e "testthat::test_file('tests/test_vitrine.R')"
# Hors ligne. Lecture seule des fichiers du dépôt.

library(testthat)
racine <- normalizePath(if (file.exists("scripts/00_regles.R")) "." else "..")
source(file.path(racine, "scripts/00_regles.R"))
source(file.path(racine, "scripts/00_base.R"))
lire <- function(f) paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")

# Pages, scripts et données du site, hors fichiers CSV (le fichier lui-même est
# retiré du dépôt par git rm au moment du commit).
fichiers_site <- function() {
  f <- list.files(file.path(racine, "site"), "\\.(html|js|css|json|svg|txt|xml)$", recursive = TRUE, full.names = TRUE)
  f[file.exists(f)]
}

test_that("Vitrine : aucune page ni script du site ne renvoie vers le CSV de la base", {
  f <- fichiers_site()
  expect_gt(length(f), 10)
  for (x in f) {
    t <- lire(x)
    expect_false(grepl("observations_publiques", t, fixed = TRUE), info = x)
    expect_false(grepl("(href|src)\\s*=\\s*\"[^\"]*\\.csv\"", t, ignore.case = TRUE), info = x)
  }
})

test_that("Vitrine : plus de bouton ni de promesse de données téléchargeables (FR et EN)", {
  pages <- list.files(file.path(racine, "site"), "\\.(html|js)$", recursive = TRUE, full.names = TRUE)
  pages <- pages[!grepl("/site/data/", pages)]        # données du terminal : textes de sources, pas de l'interface
  expect_gt(length(pages), 8)
  for (x in pages) {
    t <- lire(x)
    expect_false(grepl("Télécharger les observations|Download observations", t), info = x)
    expect_false(grepl("t[ée]l[ée]chargeable|downloadable", t, ignore.case = TRUE), info = x)
    # Les anciennes valeurs révisées ne sont plus consultables par le public : ne pas le promettre
    expect_false(grepl("reste consultable|remains available", t), info = x)
  }
})

test_that("Vitrine : nouveaux textes présents en français et en anglais", {
  idx <- lire(file.path(racine, "site/index.html"))
  expect_match(idx, '<span lang="fr">Données du terminal (JSON), sources et méthodes</span><span lang="en">Terminal data (JSON), sources and methods</span>', fixed = TRUE)
  expect_match(idx, "la nouvelle valeur s'ajoute et l'ancienne est conservée.</span>", fixed = TRUE)
  expect_match(idx, "the new value is added and the earlier one is kept.</span>", fixed = TRUE)
  ap <- lire(file.path(racine, "site/a-propos.html"))
  expect_match(ap, "simulateur de budget d’achat (version libre), données du terminal en JSON. Gratuit.</span>", fixed = TRUE)
  expect_match(ap, "purchase budget simulator (free version), terminal data in JSON. Free.</span>", fixed = TRUE)
  # Terminal : le JSON et la méthode restent proposés
  term <- lire(file.path(racine, "site/terminal.html"))
  expect_match(term, '<a class="btn ghost" href="data/terminal.json" download><span lang="fr">Données du terminal (JSON)</span><span lang="en">Terminal data (JSON)</span></a>', fixed = TRUE)
  expect_match(term, '<a class="btn ghost" href="methode.html"><span lang="fr">Méthode et gouvernance</span><span lang="en">Method and governance</span></a>', fixed = TRUE)
  # Chaque page garde ses deux langues en nombre égal
  for (p in c("index.html", "a-propos.html", "terminal.html", "methode.html")) {
    h <- lire(file.path(racine, "site", p))
    n_fr <- lengths(regmatches(h, gregexpr('<span lang="fr">', h, fixed = TRUE)))
    n_en <- lengths(regmatches(h, gregexpr('<span lang="en">', h, fixed = TRUE)))
    expect_equal(n_fr, n_en, info = p)
  }
})

test_that("Vitrine : le générateur n'écrit plus le CSV de la base", {
  # Aucun script ne l'écrit, ne le lit ni n'y renvoie
  r <- list.files(file.path(racine, "scripts"), "\\.R$", recursive = TRUE, full.names = TRUE)
  expect_gt(length(r), 15)
  for (x in r) expect_false(grepl("observations_publiques", lire(x), fixed = TRUE), info = x)
  s <- lire(file.path(racine, "scripts/00_site.R"))
  expect_false(grepl("write.csv", s, fixed = TRUE))
  expect_false(grepl("rs_site_apromac_csv", s, fixed = TRUE))
  # Le robot du lundi n'ajoute que ce que le générateur écrit
  w <- lire(file.path(racine, ".github/workflows/rubbersignal_pipeline.yml"))
  expect_false(grepl("observations_publiques", w, fixed = TRUE))
})

test_that("Catalogue public : aucune source ne renvoie vers un fichier du dépôt", {
  s <- rs_db_catalogue_series()
  p <- s[s$publiable == "oui", , drop = FALSE]
  expect_gt(nrow(p), 100)
  expect_true(all(p$url_source == "" | startsWith(p$url_source, "https://")))
  expect_false(any(grepl("data/|\\.csv|saisie", p$source, ignore.case = TRUE)))
  a <- p[p$serie_id == "APROMAC", ]
  expect_equal(a$source, "APROMAC (communiqués relayés par la presse)")
  expect_equal(a$url_source, "")
})

# Note n° 0 (16/12/2026) : elle n'est pas publiée et son envoi attend l'accord de
# l'ORP (règle « aucun signal commercial »). Le site ne promet ni date, ni gratuité
# d'un numéro, ni envoi sur demande. À revoir le jour où la note est publiée.
test_that("Note n° 0 : ni date, ni gratuité, ni envoi sur demande tant qu'elle n'est pas publiée", {
  for (p in c("index.html", "a-propos.html")) {
    h <- lire(file.path(racine, "site", p))
    expect_false(grepl("Numéro 0|Issue 0|num%C3%A9ro%200|Recevoir la note|Get the monthly note", h), info = p)
    expect_false(grepl("Décembre 2026 · Note|December 2026 · Monthly", h, fixed = FALSE), info = p)
  }
  i <- lire(file.path(racine, "site", "index.html"))
  expect_match(i, '<span lang="fr">Nous écrire</span><span lang="en">Contact us</span>', fixed = TRUE)
  a <- lire(file.path(racine, "site", "a-propos.html"))
  expect_match(a, '<span lang="fr">En préparation · Note mensuelle</span><span lang="en">In preparation · Monthly note</span>', fixed = TRUE)
})
