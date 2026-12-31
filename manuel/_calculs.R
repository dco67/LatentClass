# =====================================================================
# Manuel LatentClass — calculs (reproduisent pas à pas LatentClass)
# =====================================================================
# Chaque fonction suit le code de l'application :
#  - simulation : onglet Données > Simuler des données;
#  - préparation et estimation : bouton « Lancer l'analyse »;
#  - diagnostics : fonctions du moteur (global.R).
# Avec les mêmes réglages et les mêmes graines, l'application et le
# manuel produisent les mêmes nombres (dans un environnement R identique).

# Réglages du fil rouge (exemple suivi dans tout le manuel)
FIL_ROUGE <- list(
  N = 1000, J = 6, C = 2, K = 3, n_cov = 1, pct_missing = 0,
  separation = "random", seed_sim = 20261215L,
  K_max = 4, n_starts = 20, max_iter = 1000, seed_est = 20261215L
)

# --- Simulation (identique à l'observateur simulate_btn) --------------
lca_book_simulate <- function(N, J, C, K, n_cov = 0, pct_missing = 0,
                              separation = "random", seed) {
  nresp <- if (length(C) == 1L) rep(C, J) else C
  set.seed(as.integer(seed))
  p <- stats::runif(K); p <- p / sum(p)
  probs <- if (separation == "random") NULL else lca_sim_probs(K, nresp, separation)
  s <- poLCA::poLCA.simdata(
    N = N, ndv = J, nresp = nresp, nclass = K, probs = probs, P = p,
    pctmiss = pct_missing / 100, missval = pct_missing > 0, niv = n_cov
  )
  d <- s$dat
  d$true_class <- factor(s$trueclass, levels = 1:K, labels = paste0("Classe", 1:K))
  list(data = d, vars = paste0("Y", 1:J), probs = s$probs, P = s$P,
       b = if (n_cov > 0) s$b else NULL, trueclass = s$trueclass,
       nresp = nresp, separation = separation)
}

# --- Préparation et estimation (identiques à run_analysis) -------------
lca_book_prepare <- function(data, vars) {
  d <- data.frame(data)
  labels <- list()
  for (v in vars) {
    f <- factor(d[[v]])
    labels[[v]] <- levels(f)
    d[[v]] <- factor(as.integer(f))
  }
  answered <- rowSums(!is.na(d[, vars, drop = FALSE]))
  rows <- which(answered > 0L)
  list(data = d[rows, , drop = FALSE], rows = rows, labels = labels,
       n_partial = sum(answered > 0L & answered < length(vars)),
       n_empty = sum(answered == 0L))
}

lca_book_fit <- function(prep, vars, K_max, n_starts, max_iter, seed) {
  f <- stats::as.formula(paste("cbind(", paste(vars, collapse = ", "), ") ~ 1"))
  set.seed(as.integer(seed))
  lca_fit_series(f, prep$data, 1:K_max, nrep = n_starts, maxiter = max_iter, tol = 1e-5)
}

# Tableau d'ajustement (onglet Ajustement du modèle)
lca_book_fit_table <- function(models) {
  do.call(rbind, lapply(names(models), function(k) {
    m <- models[[k]]; ic <- lca_ic(m); s <- lca_modal_sizes(m)
    data.frame(K = as.integer(k), npar = m$npar, ddl = m$resid.df, LL = m$llik,
               AIC = ic[["AIC"]], BIC = ic[["BIC"]], saBIC = ic[["saBIC"]],
               CAIC = ic[["CAIC"]], AIC3 = ic[["AIC3"]],
               entropie = lca_entropy(m), petite = min(s) / sum(s),
               iter = m$numiter, converge = m$numiter < m$maxiter)
  }))
}

# Comparaison classes prédites / classes génératrices (onglet Prédictions)
lca_book_accuracy <- function(model, trueclass) {
  K <- lca_k(model)
  pred <- if (K == 1L) rep(1L, model$N) else as.integer(model$predclass)
  if (K != length(unique(trueclass))) return(NULL)
  agree <- as.matrix(table(factor(pred, levels = 1:K), factor(trueclass, levels = 1:K)))
  map <- lca_solve_assignment(-agree)
  tab <- table(Predite = factor(map[pred], levels = 1:K), Reelle = factor(trueclass, levels = 1:K))
  list(table = tab, accuracy = mean(map[pred] == trueclass), map = map)
}

# Plafond de classification (vrais paramètres) — Infos de simulation
lca_book_benchmark <- function(sim) {
  d <- sim$data; K <- length(sim$P)
  prior <- if (!is.null(sim$b)) {
    X <- cbind(1, as.matrix(d[, grep("^X[0-9]+$", names(d)), drop = FALSE]))
    eta <- X %*% cbind(0, sim$b); ex <- exp(eta - apply(eta, 1, max)); ex / rowSums(ex)
  } else matrix(sim$P, nrow = nrow(d), ncol = K, byrow = TRUE)
  post <- lca_true_posterior(d[, sim$vars, drop = FALSE], sim$probs, prior)
  list(entropy = 1 - sum(-post * log(pmax(post, 1e-300))) / (nrow(post) * log(K)),
       accuracy = mean(max.col(post, ties.method = "first") == sim$trueclass),
       mean_max = mean(apply(post, 1, max)))
}

# Résumé de l'incertitude de classification (onglet Prédictions)
lca_book_posterior_summary <- function(model) {
  mx <- apply(as.matrix(model$posterior), 1, max)
  list(mean = mean(mx), median = stats::median(mx), below70 = mean(mx < 0.70), max = mx)
}

# Écart entre profils générateurs et estimés (onglet Prédictions)
lca_book_truth_profiles <- function(model, sim, vars) {
  map <- lca_align_to_truth(model, sim$probs, vars)
  if (is.null(map)) return(NULL)
  rows <- list()
  for (j in seq_along(vars)) for (k in seq_len(lca_k(model))) {
    est <- model$probs[[j]]; gen <- sim$probs[[j]]
    for (c in seq_len(ncol(est))) rows[[length(rows) + 1L]] <- data.frame(
      item = vars[j], cat = c, classe = k, gen_classe = map[k],
      gen = gen[map[k], c], est = est[k, c])
  }
  pr <- do.call(rbind, rows)
  list(map = map, table = pr, mad = mean(abs(pr$est - pr$gen)),
       P = data.frame(classe = seq_len(lca_k(model)), gen = sim$P[map], est = model$P))
}

# =====================================================================
# Fil rouge : simulation, estimation et tous les diagnostics
# =====================================================================
calculer_fil_rouge <- function() {
  fr <- FIL_ROUGE
  sim <- lca_book_simulate(fr$N, fr$J, fr$C, fr$K, fr$n_cov, fr$pct_missing,
                           fr$separation, fr$seed_sim)
  prep <- lca_book_prepare(sim$data, sim$vars)
  models <- lca_book_fit(prep, sim$vars, fr$K_max, fr$n_starts, fr$max_iter, fr$seed_est)
  tab <- lca_book_fit_table(models)
  adm <- which(tab$converge & tab$ddl >= 0)
  bic_best <- tab$K[adm][which.min(tab$BIC[adm])]
  comp <- lca_compare_table(models)
  lrt <- lapply(2:fr$K_max, function(k) lca_lrt_approx(models[[as.character(k)]],
                                                         models[[as.character(k - 1)]]))
  per_k <- lapply(models, function(m) list(
    avepp = lca_avepp(m),
    post = lca_book_posterior_summary(m),
    acc = lca_book_accuracy(m, sim$trueclass),
    bvr = if (lca_k(m) >= 1) lca_bvr(m, prep$data, sim$vars) else NULL,
    patterns = lca_pattern_residuals(m)
  ))
  truth <- lca_book_truth_profiles(models[[as.character(fr$K)]], sim, sim$vars)
  naive <- tryCatch(lca_naive_multinom(models[[as.character(fr$K)]]$predclass,
                                       prep$data[, "X1", drop = FALSE], 1L),
                    error = function(e) NULL)
  list(settings = fr, sim = sim, prep = prep, models = models, table = tab,
       bic_best = bic_best, compare = comp, lrt = lrt, per_k = per_k,
       truth = truth, naive = naive, benchmark = lca_book_benchmark(sim))
}

# BLRT du fil rouge (onglet Test BLRT : 100 réplications, 3 départs)
calculer_blrt_fil_rouge <- function(fil) {
  fr <- FIL_ROUGE
  mods <- lapply(fil$models, function(m) list(P = m$P, probs = m$probs, llik = m$llik, npar = m$npar))
  lca_blrt_worker(mods, fil$prep$data, fil$sim$vars, comparisons = 1:(fr$K_max - 1L),
                  B = 100L, nrep_boot = 3L, maxiter = fr$max_iter, seed = fr$seed_est,
                  stop_first = FALSE, alpha = 0.05, progress_file = NULL)
}

# =====================================================================
# Expériences de simulation (chapitres 3, 4, 7 et 10)
# =====================================================================
calculer_experiences <- function() {
  fr <- FIL_ROUGE
  run <- function(N = 1000, J = 6, K = 3, pct = 0, sep = "random", seed = fr$seed_sim) {
    sim <- lca_book_simulate(N, J, 2, K, 0, pct, sep, seed)
    prep <- lca_book_prepare(sim$data, sim$vars)
    models <- lca_book_fit(prep, sim$vars, 4, fr$n_starts, fr$max_iter, fr$seed_est)
    tab <- lca_book_fit_table(models)
    adm <- which(tab$converge & tab$ddl >= 0)
    best <- tab$K[adm][which.min(tab$BIC[adm])]
    mK <- models[[as.character(K)]]
    acc <- lca_book_accuracy(mK, sim$trueclass[prep$rows])
    tp <- lca_book_truth_profiles(mK, sim, sim$vars)
    data.frame(N = N, pct = pct, separation = sep, bic_best = best,
               n_used = nrow(prep$data), n_complete = sum(stats::complete.cases(prep$data[, sim$vars])),
               ent_true = lca_book_benchmark(sim)$entropy,
               acc_true = lca_book_benchmark(sim)$accuracy,
               ent_est = lca_entropy(mK), acc_est = if (is.null(acc)) NA else acc$accuracy,
               mad = if (is.null(tp)) NA else tp$mad)
  }
  separation <- do.call(rbind, lapply(c("high", "medium", "low"), function(s) run(sep = s)))
  taille <- do.call(rbind, lapply(c(200, 500, 1000, 2000), function(n) run(N = n, sep = "medium")))
  manquants <- do.call(rbind, lapply(c(0, 10, 20, 30), function(p) run(pct = p, sep = "medium")))

  # Maxima locaux : 30 estimations à un seul départ du modèle à 3 classes
  fil <- lca_book_simulate(fr$N, fr$J, fr$C, fr$K, fr$n_cov, 0, "random", fr$seed_sim)
  prep <- lca_book_prepare(fil$data, fil$vars)
  f <- stats::as.formula(paste("cbind(", paste(fil$vars, collapse = ", "), ") ~ 1"))
  # Maxima locaux : 50 estimations à un seul départ, modèles à 3 et 4 classes
  maxima <- lapply(c(3, 4), function(K) {
    t(vapply(1:50, function(i) {
      set.seed(1000 + i)
      m <- poLCA::poLCA(f, prep$data, nclass = K, nrep = 1, maxiter = fr$max_iter, tol = 1e-5,
                        na.rm = FALSE, verbose = FALSE, calc.se = FALSE)
      c(llik = m$llik, iter = m$numiter)
    }, numeric(2)))
  })
  names(maxima) <- c("K3", "K4")
  list(separation = separation, taille = taille, manquants = manquants, maxima = maxima)
}
