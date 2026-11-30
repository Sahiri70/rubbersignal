# Tests testthat : note mensuelle (scripts/10_note_mensuelle.R).
# Usage (depuis la racine) : Rscript -e "testthat::test_file('tests/test_note.R')"
# Hors ligne : relit les données publiques du site déjà présentes dans le dépôt.

library(testthat)
racine <- normalizePath(if (file.exists("scripts/00_regles.R")) "." else "..")
source(file.path(racine, "scripts/10_note_mensuelle.R"))
d <- nm_charger(racine)

test_that("formats français et anglais", {
  expect_equal(nm_num(1234.5, 1, "fr"), "1 234,5")
  expect_equal(nm_num(1234.5, 1, "en"), "1,234.5")
  expect_equal(nm_pct(-9.45, 1, "fr"), "−9,4 %")
  expect_equal(nm_pct(0.68, 1, "en", signe = TRUE), "+0.7%")
  expect_equal(nm_mois("2026-09", "fr"), "septembre 2026")
  expect_equal(nm_mois("2026-09", "en"), "September 2026")
})

test_that("textes : chaque bloc existe dans les deux langues et tous les repères sont remplacés", {
  for (lg in c("fr", "en")) {
    v <- nm_valeurs(d, lg)
    for (b in c(paste0("synthese_", 1:5), "lecture_prix", "lecture_eudr")) {
      s <- nm_texte(d, 0, lg, b, v)
      expect_false(grepl("\\{[a-z_0-9]+\\}", s), info = paste(lg, b))
      expect_gt(nchar(s), 40)
    }
  }
  bad <- d; bad$tx$texte[1] <- "Valeur {inconnue}"
  expect_error(nm_texte(bad, 0, bad$tx$langue[1], bad$tx$bloc[1], nm_valeurs(bad, bad$tx$langue[1])), "repère non remplacé")
})

test_that("note : 6 pages, non indexée, sans ressource externe, bandeau tant que les textes sont en projet", {
  for (lg in c("fr", "en")) {
    h <- nm_html(d, 0, lg, as.Date("2026-12-15"))
    expect_equal(lengths(regmatches(h, gregexpr('<section class="page">', h, fixed = TRUE))), 6)
    expect_match(h, 'name="robots" content="noindex, nofollow"', fixed = TRUE)
    expect_false(grepl('src="https?://|href="https?://[^"]*\\.css|<script', h))       # aucune ressource externe
    expect_match(h, "contact@rubbersignal.com", fixed = TRUE)
    expect_false(grepl("gmail", h, ignore.case = TRUE))
    if (!nm_statut_valide(d, 0)) expect_match(h, 'class="projet"', fixed = TRUE)
  }
  ok <- d; ok$tx$statut <- "valide"; ok$ve$statut <- "valide"
  expect_false(grepl('class="projet"', nm_html(ok, 0, "fr"), fixed = TRUE))
})

test_that("note : aucune cotation sous licence ni nom d'entreprise dans les chiffres EUDR", {
  h <- gsub("data:image/[a-z]+;base64,[A-Za-z0-9+/=]+", "", nm_html(d, 0, "fr"))   # l'image codée contient des lettres au hasard
  expect_false(grepl("SGX|SICOM|MRB|IndexMundi|LGM|Lewis", h))
  t4 <- regmatches(h, regexpr("Le risque EUDR.*?</table>", h))
  expect_false(grepl("Firestone|SAPH|HEVECAM|SIFCA|Bridgestone|Michelin", t4, ignore.case = TRUE))
})

test_that("rubrique EUDR ce mois-ci : échéances à venir, chaque entrée sourcée en https", {
  expect_true(all(grepl("^https://", d$ve$url)))
  expect_true(all(nzchar(d$ve$texte_fr) & nzchar(d$ve$texte_en) & nzchar(d$ve$source)))
  expect_true(all(d$ve$type %in% c("echeance", "consigne", "classement")))
  h <- nm_html(d, 0, "fr", as.Date("2026-12-15"))
  expect_match(h, "EUDR ce mois-ci", fixed = TRUE)
  expect_match(h, "30/12/2026", fixed = TRUE)
  h2 <- nm_html(d, 0, "fr", as.Date("2027-01-15"))                    # échéance passée : retirée des « Échéances »
  ech <- regmatches(h2, regexpr("Échéances</h3><ul class=\"veille\">.*?</ul>", h2))
  expect_false(grepl("30/12/2026", ech))
  ok <- d; ok$tx$statut <- "valide"; ok$ve$statut <- "projet"
  expect_false(nm_statut_valide(ok, 0))                                # la veille compte aussi dans la validation
})

test_that("garde-fou : une note en projet n'est pas écrite dans le site public", {
  code <- paste(readLines(file.path(racine, "scripts/10_note_mensuelle.R"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect_match(code, 'if (nm_statut_valide(d, numero)) file.path("site/notes"', fixed = TRUE)
})
