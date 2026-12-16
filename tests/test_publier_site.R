# Tests testthat : robot de publication vers le dépôt public (étape 4 de la
# bascule en deux dépôts, 16/12/2026) : .github/workflows/publier_site.yml.
#   1. YAML valide (yaml::read_yaml) pour tous les workflows ;
#   2. déclenché seulement après un passage RÉUSSI du pipeline hebdomadaire
#      (nom exact relu dans son fichier), ou à la main depuis master ;
#   3. permissions minimales (contents: read), concurrence, actions épinglées par
#      empreinte complète, mêmes versions que les workflows actuels ;
#   4. un seul secret, SITE_DEPLOY_TOKEN, jamais affiché ni écrit dans la
#      configuration git ; dépôt cible Sahiri70/rubbersignal-site ; copie de
#      site/ seulement ;
#   5. sans le secret : passage vert, message clair, rien n'est publié. Les
#      scripts des étapes sont réellement exécutés avec bash (s'il est présent).
# Usage (depuis la racine) : Rscript -e "testthat::test_file('tests/test_publier_site.R')"
# Hors ligne : aucun appel réseau, aucun jeton réel (valeur factice).

library(testthat)
racine <- normalizePath(if (file.exists("scripts/00_regles.R")) "." else "..")
wf <- function(f) file.path(racine, ".github/workflows", f)
f_pub <- wf("publier_site.yml"); f_pipe <- wf("rubbersignal_pipeline.yml"); f_pages <- wf("pages.yml")
lire <- function(f) paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
`%||%` <- function(a, b) if (is.null(a)) b else a
declencheurs <- function(w) w[["on"]] %||% w[["TRUE"]]          # YAML 1.1 : « on » est lu TRUE
etape <- function(w, nom) {
  s <- Filter(function(x) identical(x$name, nom), w$jobs$publier$steps)
  if (length(s) == 1) s[[1]] else stop("Étape introuvable ou en double : ", nom)
}
NOM_CONFIG <- "Publication configurée ?"; NOM_CONTROLE <- "Contrôle du dossier site/"
NOM_COPIE <- "Copier le site construit"; NOM_PUSH <- "Publier (commit et push vers le dépôt public)"

test_that("Workflows : YAML valide (yaml::read_yaml)", {
  skip_if_not_installed("yaml")
  fs <- list.files(file.path(racine, ".github/workflows"), "\\.ya?ml$", full.names = TRUE)
  expect_true(all(file.exists(c(f_pub, f_pipe))))
  expect_gte(length(fs), 2)
  for (f in fs) {
    w <- yaml::read_yaml(f)
    expect_true(is.character(w$name) && nzchar(w$name), info = f)
    expect_gt(length(w$jobs), 0)
    expect_false(is.null(declencheurs(w)), info = f)
  }
})

test_that("Publier le site : après un passage réussi du pipeline hebdomadaire, ou à la main depuis master", {
  skip_if_not_installed("yaml")
  w <- yaml::read_yaml(f_pub); p <- yaml::read_yaml(f_pipe)
  expect_equal(w$name, "Publier le site (dépôt public)")
  on <- declencheurs(w)
  expect_setequal(names(on), c("workflow_dispatch", "workflow_run"))   # ni push, ni pull_request, ni schedule
  expect_equal(on$workflow_run$workflows, p$name)                     # nom exact, relu dans le pipeline
  expect_equal(p$name, "RubberSignal Weekly Pipeline")
  expect_equal(on$workflow_run$types, "completed")
  expect_equal(on$workflow_run$branches, "master")
  # Ancien site (pages.yml, retiré à l'étape 7 de la bascule) : suit le même pipeline tant qu'il existe
  if (file.exists(f_pages)) expect_equal(declencheurs(yaml::read_yaml(f_pages))$workflow_run$workflows, p$name)
  expect_equal(names(w$jobs), "publier")
  cond <- w$jobs$publier[["if"]]
  expect_match(cond, "(github.event_name == 'workflow_dispatch' && github.ref == 'refs/heads/master')", fixed = TRUE)
  expect_match(cond, "(github.event_name == 'workflow_run' && github.event.workflow_run.conclusion == 'success' && github.event.workflow_run.head_branch == 'master')", fixed = TRUE)
  expect_false(grepl("always\\(\\)|failure|cancelled|skipped", cond))
})

test_that("Publier le site : permissions minimales, concurrence, durée bornée", {
  skip_if_not_installed("yaml")
  w <- yaml::read_yaml(f_pub)
  expect_identical(w$permissions, list(contents = "read"))
  for (j in w$jobs) expect_null(j$permissions)                         # aucun droit ajouté par job
  expect_equal(w$concurrency$group, "publier-site")
  expect_false(w$concurrency[["cancel-in-progress"]])
  expect_equal(w$jobs$publier[["timeout-minutes"]], 10)
  expect_equal(w$jobs$publier[["runs-on"]], "ubuntu-22.04")
})

test_that("Publier le site : actions épinglées par empreinte complète, mêmes versions que les workflows actuels", {
  uses <- function(f) {
    l <- grep("^\\s*(-\\s*)?uses:", readLines(f, warn = FALSE, encoding = "UTF-8"), value = TRUE)
    trimws(sub("^\\s*(-\\s*)?uses:\\s*", "", l))
  }
  u <- uses(f_pub)
  expect_length(u, 2)
  expect_true(all(grepl("^[A-Za-z0-9_.-]+/[A-Za-z0-9_./-]+@[0-9a-f]{40} # v[0-9.]+$", u)))
  connues <- sub(" .*", "", c(uses(f_pipe), if (file.exists(f_pages)) uses(f_pages)))
  expect_true(all(sub(" .*", "", u) %in% connues))
})

test_that("Publier le site : un seul secret, SITE_DEPLOY_TOKEN, jamais affiché ni écrit dans la configuration git", {
  t <- lire(f_pub); l <- readLines(f_pub, warn = FALSE, encoding = "UTF-8")
  expect_equal(unique(regmatches(t, gregexpr("secrets\\.[A-Za-z0-9_]+", t))[[1]]), "secrets.SITE_DEPLOY_TOKEN")
  # 3 usages : présence (vrai/faux), checkout du dépôt public, git push
  expect_equal(lengths(regmatches(t, gregexpr("secrets.SITE_DEPLOY_TOKEN", t, fixed = TRUE))), 3L)
  expect_match(t, "SECRET_PRESENT: ${{ secrets.SITE_DEPLOY_TOKEN != '' }}", fixed = TRUE)
  # La variable qui porte le jeton n'apparaît qu'à deux endroits : sa déclaration et l'assistant d'identification
  j <- grep("JETON", l, value = TRUE)
  expect_length(j, 2)
  expect_match(j[1], "^\\s*JETON: \\$\\{\\{ secrets\\.SITE_DEPLOY_TOKEN \\}\\}$")
  expect_match(j[2], "credential.helper='!f() { if [ \"$1\" = get ]; then echo username=x-access-token; echo \"password=${JETON}\"; fi; }; f'", fixed = TRUE)
  # Jamais dans .git/config ni dans une adresse ; pas de trace des commandes
  conf <- grep("git config", l, value = TRUE)
  expect_true(all(grepl("git config user\\.(name|email) ", conf)))
  expect_false(grepl("extraheader|insteadOf|x-access-token:|https://[^[:space:]\"']*@", t, ignore.case = TRUE))
  expect_false(grepl("set -[a-z]*x|set -o xtrace|::add-mask::|ACTIONS_STEP_DEBUG", t))
  expect_match(t, "git -c credential.helper= \\", fixed = TRUE)          # assistants du système neutralisés
  skip_if_not_installed("yaml")
  w <- yaml::read_yaml(f_pub)
  co <- Filter(function(s) startsWith(s$uses %||% "", "actions/checkout@"), w$jobs$publier$steps)
  expect_length(co, 2)
  for (s in co) expect_false(s$with[["persist-credentials"]], info = s$name)
  # Le jeton n'est donné qu'aux étapes qui en ont besoin, et seulement si le secret existe
  avec_jeton <- Filter(function(s) grepl("SITE_DEPLOY_TOKEN", paste(unlist(s), collapse = " ")), w$jobs$publier$steps)
  expect_equal(vapply(avec_jeton, function(s) s$name, ""), c(NOM_CONFIG, "Checkout du dépôt public", NOM_PUSH))
  expect_equal(etape(w, NOM_PUSH)$env$GIT_TERMINAL_PROMPT, "0")
})

test_that("Publier le site : dépôt cible Sahiri70/rubbersignal-site, copie du dossier site/ seulement", {
  t <- lire(f_pub)
  # Seul dépôt nommé (le point final d'une phrase n'est pas pris dans le nom)
  expect_equal(unique(regmatches(t, gregexpr("Sahiri70/[A-Za-z0-9_.-]*[A-Za-z0-9_-]", t))[[1]]), "Sahiri70/rubbersignal-site")
  skip_if_not_installed("yaml")
  w <- yaml::read_yaml(f_pub)
  co <- Filter(function(s) startsWith(s$uses %||% "", "actions/checkout@"), w$jobs$publier$steps)
  expect_null(co[[1]]$with$repository); expect_equal(co[[1]]$with$path, "prive")
  expect_equal(co[[2]]$with$repository, "Sahiri70/rubbersignal-site")
  expect_equal(co[[2]]$with$ref, "main"); expect_equal(co[[2]]$with$path, "public")
  cp <- etape(w, NOM_COPIE)$run
  expect_equal(strsplit(trimws(cp), "\n")[[1]],
               c("set -euo pipefail", "rm -rf public/site", "mkdir -p public/site", "cp -R prive/site/. public/site/"))
  pu <- etape(w, NOM_PUSH)
  expect_equal(pu[["working-directory"]], "public")
  lignes <- trimws(strsplit(pu$run, "\n")[[1]])
  expect_equal(grep("^git add", lignes, value = TRUE), "git add -A site")
  expect_equal(grep("push", lignes, value = TRUE), "push origin HEAD:main")
  expect_false(grepl("--force|[[:space:]]-f[[:space:]]|rsync|git rm", pu$run))
})

# ── Exécution réelle des scripts des étapes (bash et find GNU requis) ─────────
bash <- local({
  b <- Sys.which("bash")
  ok <- nzchar(b) && any(grepl("GNU findutils", tryCatch(suppressWarnings(
    system2(b, c("-c", shQuote("find --version")), stdout = TRUE, stderr = TRUE)), error = function(e) "")))
  if (ok) unname(b) else ""
})
ecrire_lf <- function(lignes, f) { con <- file(f, open = "wb"); on.exit(close(con)); writeBin(charToRaw(enc2utf8(paste0(paste(lignes, collapse = "\n"), "\n"))), con) }
shq <- function(x) paste0("'", gsub("'", "'\\\\''", x), "'")
posix <- function(p) normalizePath(p, winslash = "/", mustWork = FALSE)
# Lance le script d'une étape comme GitHub (bash -e -o pipefail), dans `dossier`, avec `env`
lancer <- function(script, env = character(), dossier = tempdir()) {
  f <- tempfile(fileext = ".sh")
  ecrire_lf(c(paste("cd", shq(posix(dossier))), if (length(env)) paste0("export ", names(env), "=", vapply(env, shq, "")),
              gsub("\r", "", script)), f)
  out <- suppressWarnings(system2(bash, c("-e", "-o", "pipefail", shQuote(posix(f))), stdout = TRUE, stderr = TRUE, timeout = 60))
  list(code = attr(out, "status") %||% 0L, sortie = paste(out, collapse = "\n"))
}
gh_fichiers <- function() { d <- tempfile(); dir.create(d); o <- file.path(d, "output"); s <- file.path(d, "summary")
  file.create(o, s); list(dir = d, env = c(GITHUB_OUTPUT = posix(o), GITHUB_STEP_SUMMARY = posix(s)), output = o, summary = s) }

test_that("Sans le secret : passage vert, message clair, aucune étape de publication", {
  skip_if_not_installed("yaml")
  w <- yaml::read_yaml(f_pub)
  # Toute étape qui touche au dépôt public ne s'exécute que si le secret existe
  for (n in c("Checkout du dépôt public", NOM_COPIE, NOM_PUSH))
    expect_equal(etape(w, n)[["if"]], "steps.config.outputs.configure == 'true'", info = n)
  for (n in c(NOM_CONFIG, "Checkout du dépôt privé", NOM_CONTROLE)) expect_null(etape(w, n)[["if"]], info = n)
  expect_equal(etape(w, NOM_CONFIG)$id, "config")
  expect_equal(etape(w, NOM_CONTROLE)$env$CONFIGURE, "${{ steps.config.outputs.configure }}")
  skip_if(!nzchar(bash), "bash avec find GNU absent")
  g <- gh_fichiers()
  r <- lancer(etape(w, NOM_CONFIG)$run, c(SECRET_PRESENT = "false", g$env), g$dir)
  expect_equal(r$code, 0L)
  expect_equal(readLines(g$output), "configure=false")
  expect_match(r$sortie, "::notice title=Publication non configurée::Publication vers le dépôt public non configurée (secret SITE_DEPLOY_TOKEN absent) : rien n'est publié.", fixed = TRUE)
  expect_match(paste(readLines(g$summary, encoding = "UTF-8"), collapse = "\n"), "Publication vers le dépôt public non configurée", fixed = TRUE)
  g2 <- gh_fichiers()
  r2 <- lancer(etape(w, NOM_CONFIG)$run, c(SECRET_PRESENT = "true", g2$env), g2$dir)
  expect_equal(r2$code, 0L); expect_equal(readLines(g2$output), "configure=true")
  expect_false(grepl("::notice", r2$sortie))
})

test_that("Contrôle du dossier site/ : conforme sur le site réel, refus en rouge si configuré, avertissement à blanc sinon", {
  skip_if_not_installed("yaml")
  skip_if(!nzchar(bash), "bash avec find GNU absent")
  ctl <- etape(yaml::read_yaml(f_pub), NOM_CONTROLE)$run
  # Copie du site réel du dépôt, sans le CSV retiré le 16/12/2026 (git rm au commit)
  d <- tempfile(); dir.create(file.path(d, "prive"), recursive = TRUE)
  file.copy(file.path(racine, "site"), file.path(d, "prive"), recursive = TRUE)
  unlink(file.path(d, "prive/site/data/observations_publiques.csv"))
  ok <- lancer(ctl, c(CONFIGURE = "true"), d)
  expect_equal(ok$code, 0L); expect_match(ok$sortie, "Contrôle du dossier site/ : conforme.", fixed = TRUE)
  # Fichiers interdits : CSV de la base, script R, fichier caché
  writeLines("serie_id,valeur", file.path(d, "prive/site/data/observations_publiques.csv"))
  writeLines("x", file.path(d, "prive/site/data/extrait.R")); writeLines("", file.path(d, "prive/site/.nojekyll"))
  rouge <- lancer(ctl, c(CONFIGURE = "true"), d)
  expect_equal(rouge$code, 1L)
  expect_match(rouge$sortie, "::error::Contrôle du dossier site/ en échec : rien n'est publié.", fixed = TRUE)
  for (x in c("observations_publiques.csv", "extrait.R", ".nojekyll")) expect_match(rouge$sortie, x, fixed = TRUE, info = x)
  blanc <- lancer(ctl, c(CONFIGURE = "false"), d)
  expect_equal(blanc$code, 0L)
  expect_match(blanc$sortie, "::warning::Contrôle à blanc du dossier site/", fixed = TRUE)
  # Page manquante
  unlink(file.path(d, c("prive/site/data/observations_publiques.csv", "prive/site/data/extrait.R", "prive/site/.nojekyll", "prive/site/methode.html")))
  manque <- lancer(ctl, c(CONFIGURE = "true"), d)
  expect_equal(manque$code, 1L); expect_match(manque$sortie, "Manquant : site/methode.html", fixed = TRUE)
})

test_that("Assistant d'identification : jeton donné à git en mémoire, seulement à la demande « get »", {
  skip_if(!nzchar(bash), "bash avec find GNU absent")
  skip_if(!nzchar(Sys.which("git")), "git absent")
  l <- readLines(f_pub, warn = FALSE, encoding = "UTF-8")
  aide <- sub("^.*credential\\.helper='([^']+)'.*$", "\\1", grep("credential.helper='!f()", l, value = TRUE, fixed = TRUE))
  expect_length(aide, 1)
  expect_match(aide, "^!f\\(\\) \\{ .* \\}; f$")
  d <- tempfile(); dir.create(d); factice <- "valeur-factice-de-test"
  # Comme git l'appelle : la commande, suivie de l'opération demandée
  g <- lancer(paste(sub("^!", "", aide), "get"), c(JETON = factice), d)
  expect_equal(g$code, 0L); expect_equal(g$sortie, paste0("username=x-access-token\npassword=", factice))
  for (op in c("store", "erase")) {
    s <- lancer(paste(sub("^!", "", aide), op), c(JETON = factice), d)
    expect_equal(s$code, 0L, info = op); expect_equal(s$sortie, "", info = op)
  }
  # Par git lui-même, sans réseau : les assistants du système sont neutralisés, aucune invite
  ecrire_lf(c("protocol=https", "host=github.com", "path=Sahiri70/rubbersignal-site", ""), file.path(d, "demande"))
  r <- lancer(paste0("git -c credential.helper= -c credential.helper=", shq(aide), " credential fill < demande"),
              c(JETON = factice, GIT_TERMINAL_PROMPT = "0", GCM_INTERACTIVE = "never"), d)
  expect_equal(r$code, 0L)
  expect_match(r$sortie, "username=x-access-token", fixed = TRUE)
  expect_match(r$sortie, paste0("password=", factice), fixed = TRUE)
})
