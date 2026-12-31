# =====================================================================
# LatentClass — fonctions du moteur (global.R)
# ---------------------------------------------------------------------
# Lot A (décembre 2026). Ce fichier remplace l'ancien global.R (309 Ko),
# qui contenait d'anciennes copies du serveur et une version compilée de
# poLCAExtra. L'ancien fichier est conservé dans _historique\.
#
# L'estimation repose directement sur poLCA. Les diagnostics ci-dessous
# sont calculés par l'application elle-même :
#   - entropie relative;
#   - tableau de comparaison des solutions;
#   - test du rapport de vraisemblance approché (de type LMR);
#   - résidus bivariés (BVR);
#   - résidus des patrons de réponse;
#   - BLRT (bootstrap paramétrique), exécuté dans un processus séparé.
# =====================================================================

# ---------------------------------------------------------------------
# Estimation d'une série de modèles à 1, 2, ..., K classes
# ---------------------------------------------------------------------
# Les valeurs manquantes des indicateurs sont conservées (na.rm = FALSE) :
# poLCA utilise alors toute l'information disponible pour chaque
# observation (estimation par maximum de vraisemblance sous MAR), au lieu
# d'éliminer toute ligne incomplète.
lca_fit_series <- function(formula, data, classes, nrep, maxiter, tol = 1e-5) {
  models <- list()
  for (k in classes) {
    models[[as.character(k)]] <- poLCA::poLCA(
      formula = formula, data = data, nclass = k,
      maxiter = maxiter, nrep = nrep, tol = tol,
      na.rm = FALSE, verbose = FALSE,
      # calc.se = FALSE : l'application n'utilise pas les erreurs standard
      # de poLCA, et leur calcul (poLCA 1.6) appelle diag() sur un scalaire
      # pour un modèle à 2 classes sans covariable. diag(v) crée alors une
      # matrice v x v : avec une variance de 100 000, plus de 70 Go.
      calc.se = FALSE
    )
  }
  models
}

# Jeux d'exemple de poLCAExtra, fournis dans le dossier data/ de l'app
load_example_rda <- function(name) {
  e <- new.env()
  f <- file.path("data", paste0(name, ".rda"))
  if (file.exists(f)) {
    load(f, envir = e)
  } else {
    utils::data(list = name, package = "poLCAExtra", envir = e)
  }
  get(name, envir = e)
}

# Indicateurs plausibles d'un fichier importé : 2 à 10 modalités observées
# et, s'ils sont numériques, des codes entiers de 0 à 9.
lca_guess_indicators <- function(df) {
  ok <- vapply(df, function(x) {
    v <- x[!is.na(x)]
    nv <- length(unique(v))
    if (nv < 2L || nv > 10L) return(FALSE)
    if (is.numeric(v)) return(all(v == floor(v) & v >= 0 & v <= 9))
    TRUE
  }, logical(1))
  names(df)[ok]
}

# Nombre de classes d'un modèle poLCA
lca_k <- function(model) length(model$P)

# ---------------------------------------------------------------------
# Entropie relative (Ramaswamy et al., 1993) : 1 = classification nette
# ---------------------------------------------------------------------
lca_entropy <- function(model) {
  post <- as.matrix(model$posterior)
  K <- ncol(post)
  if (K < 2L) return(NA_real_)
  post <- post[stats::complete.cases(post), , drop = FALSE]
  e <- -sum(post * log(pmax(post, 1e-300)))
  1 - e / (nrow(post) * log(K))
}

# Effectifs modaux (classification selon la probabilité postérieure maximale)
lca_modal_sizes <- function(model) {
  K <- lca_k(model)
  if (K == 1L) return(stats::setNames(model$N, "1"))
  tab <- table(factor(model$predclass, levels = seq_len(K)))
  stats::setNames(as.integer(tab), names(tab))
}

# ---------------------------------------------------------------------
# Test du rapport de vraisemblance approché (de type LMR)
# ---------------------------------------------------------------------
# Statistique : LR = 2 (LL_K - LL_{K-1}).
# Correction de Lo, Mendell et Rubin (2001) : LR / (1 + 1/(d ln N)),
# où d est le nombre de paramètres ajoutés.
# AVERTISSEMENT : la valeur p est obtenue en comparant la statistique
# corrigée à une loi du khi-deux à d degrés de liberté. Pour comparer
# K et K - 1 classes, les conditions de cette approximation ne sont pas
# remplies; le véritable test de Lo-Mendell-Rubin utilise une autre loi
# de référence (somme pondérée de khi-deux). La valeur p est indicative.
lca_lrt_approx <- function(model_big, model_small) {
  n <- model_big$N
  lr <- 2 * (model_big$llik - model_small$llik)
  d <- model_big$npar - model_small$npar
  adj <- if (d > 0) lr / (1 + 1 / (d * log(n))) else NA_real_
  list(
    k_big = lca_k(model_big), k_small = lca_k(model_small),
    lr = lr, lr_adj = adj, df = d,
    p = if (is.finite(adj) && d > 0) stats::pchisq(adj, d, lower.tail = FALSE) else NA_real_
  )
}

# ---------------------------------------------------------------------
# Tableau de comparaison des solutions
# ---------------------------------------------------------------------
lca_compare_table <- function(models) {
  ks <- sort(as.integer(names(models)))
  rows <- lapply(seq_along(ks), function(i) {
    m <- models[[as.character(ks[i])]]
    sizes <- lca_modal_sizes(m)
    pct <- round(100 * sizes / sum(sizes), 1)
    lrt <- if (i > 1L) lca_lrt_approx(m, models[[as.character(ks[i - 1L])]]) else NULL
    data.frame(
      Classes = ks[i],
      Parametres = m$npar,
      ddl = m$resid.df,
      LL = m$llik,
      AIC = m$aic,
      BIC = m$bic,
      Entropie = lca_entropy(m),
      LR_ajuste = if (is.null(lrt)) NA_real_ else lrt$lr_adj,
      ddl_test = if (is.null(lrt)) NA_real_ else lrt$df,
      p_approx = if (is.null(lrt) || ks[i] != ks[i - 1L] + 1L) NA_real_ else lrt$p,
      Tailles = paste0(formatC(pct, format = "f", digits = 1), " %", collapse = " | "),
      Plus_petite = min(pct),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

# ---------------------------------------------------------------------
# Codes entiers 1..K des indicateurs tels qu'estimés par poLCA
# ---------------------------------------------------------------------
lca_codes <- function(data, vars) {
  out <- lapply(vars, function(v) {
    x <- data[[v]]
    if (is.factor(x)) as.integer(as.character(x)) else as.integer(x)
  })
  names(out) <- vars
  as.data.frame(out, check.names = FALSE)
}

# ---------------------------------------------------------------------
# Résidus bivariés (BVR) : indépendance locale par paire d'indicateurs
# ---------------------------------------------------------------------
# Pour chaque paire (j, l), on compare le tableau croisé observé au
# tableau attendu sous le modèle :
#   E_ab = n_jl * sum_k P(C = k) P(Y_j = a | k) P(Y_l = b | k),
# où n_jl est le nombre d'observations ayant répondu aux deux indicateurs.
# X² de Pearson, ddl = (C_j - 1)(C_l - 1) et BVR = X² / ddl
# (Vermunt et Magidson). Le calcul ne dépend que du nombre de catégories,
# jamais du nombre de patrons possibles.
lca_bvr <- function(model, data, vars) {
  y <- lca_codes(data, vars)
  P <- model$P
  probs <- model$probs
  J <- length(vars)
  if (J < 2L) return(NULL)
  res <- list()
  for (j in 1:(J - 1L)) for (l in (j + 1L):J) {
    pj <- probs[[j]]; pl <- probs[[l]]
    Cj <- ncol(pj); Cl <- ncol(pl)
    ok <- !is.na(y[[j]]) & !is.na(y[[l]])
    n <- sum(ok)
    if (n == 0L) next
    O <- table(factor(y[[j]][ok], levels = seq_len(Cj)),
               factor(y[[l]][ok], levels = seq_len(Cl)))
    E <- matrix(0, Cj, Cl)
    for (k in seq_along(P)) E <- E + P[k] * outer(pj[k, ], pl[k, ])
    E <- n * E
    keep <- E > 1e-10
    x2 <- sum(((O - E)^2 / E)[keep])
    df <- (Cj - 1L) * (Cl - 1L)
    res[[length(res) + 1L]] <- data.frame(
      Paire = paste(vars[j], "×", vars[l]),
      n = n, X2 = x2, ddl = df, BVR = x2 / df,
      p = stats::pchisq(x2, df, lower.tail = FALSE),
      stringsAsFactors = FALSE
    )
  }
  out <- do.call(rbind, res)
  out[order(-out$BVR), , drop = FALSE]
}

# ---------------------------------------------------------------------
# Résidus des patrons de réponse (observations complètes)
# ---------------------------------------------------------------------
# poLCA calcule les fréquences attendues des patrons observés parmi les
# observations sans valeur manquante. Les étiquettes sont construites à
# partir des colonnes de predcell, ce qui garantit leur alignement.
lca_pattern_residuals <- function(model) {
  pc <- model$predcell
  if (is.null(pc) || nrow(pc) == 0L) return(NULL)
  item_cols <- setdiff(names(pc), c("observed", "expected"))
  pattern <- apply(pc[, item_cols, drop = FALSE], 1, function(r) paste(r, collapse = "-"))
  obs <- pc$observed
  ex <- pc$expected
  z <- (obs - ex) / sqrt(ex)
  K <- vapply(model$probs, ncol, integer(1))
  list(
    table = data.frame(Patron = pattern, Observe = obs, Attendu = ex, z = z,
                       stringsAsFactors = FALSE),
    items = item_cols,
    n_complete = sum(obs),
    n_observed_patterns = nrow(pc),
    n_possible_patterns = prod(K),
    expected_covered = sum(ex)
  )
}

# ---------------------------------------------------------------------
# BLRT : test du rapport de vraisemblance par bootstrap paramétrique
# ---------------------------------------------------------------------
# Fonction autonome, exécutée dans un processus R séparé (callr). Elle ne
# dépend que de poLCA et des arguments reçus.
#   models      : liste nommée "k" -> list(P, probs, llik, npar)
#   comparisons : valeurs de k (H0 : k classes; H1 : k + 1 classes)
# Pour chaque réplication : données simulées sous le modèle à k classes
# (avec le même motif de valeurs manquantes que les données analysées),
# puis estimation des modèles à k et k + 1 classes avec plusieurs départs.
# p = (1 + nombre de LR bootstrap >= LR observé) / (1 + B valides).
lca_blrt_worker <- function(models, data, vars, comparisons, B, nrep_boot,
                            maxiter, seed, stop_first, alpha, progress_file) {
  set.seed(seed)
  y <- data[, vars, drop = FALSE]
  y[] <- lapply(y, function(v) if (is.factor(v)) as.integer(as.character(v)) else as.integer(v))
  na_mask <- is.na(as.matrix(y))
  N <- nrow(y)
  f <- stats::as.formula(paste0("cbind(", paste(vars, collapse = ", "), ") ~ 1"))
  fit_ll <- function(d, k) {
    m <- tryCatch(
      suppressWarnings(poLCA::poLCA(f, d, nclass = k, nrep = if (k == 1L) 1L else nrep_boot,
                                    maxiter = maxiter, tol = 1e-5, na.rm = FALSE,
                                    verbose = FALSE, calc.se = FALSE)),
      error = function(e) NULL)
    if (is.null(m)) NA_real_ else m$llik
  }
  report <- function(txt) if (!is.null(progress_file)) try(writeLines(txt, progress_file), silent = TRUE)
  out <- list()
  for (k in comparisons) {
    m0 <- models[[as.character(k)]]
    m1 <- models[[as.character(k + 1L)]]
    lr_obs <- 2 * (m1$llik - m0$llik)
    lr_b <- rep(NA_real_, B)
    for (b in seq_len(B)) {
      sim <- poLCA::poLCA.simdata(N = N, probs = m0$probs, P = m0$P)$dat
      names(sim) <- vars
      sim[na_mask] <- NA
      l0 <- fit_ll(sim, k)
      l1 <- fit_ll(sim, k + 1L)
      lr_b[b] <- 2 * (l1 - l0)
      report(sprintf("%d|%d|%d|%d", k + 1L, k, b, B))
    }
    valid <- lr_b[is.finite(lr_b)]
    p <- (1 + sum(valid >= lr_obs)) / (1 + length(valid))
    out[[length(out) + 1L]] <- data.frame(
      H1 = k + 1L, H0 = k,
      LL_H0 = m0$llik, LL_H1 = m1$llik,
      LR = lr_obs, Parametres = m1$npar - m0$npar,
      Moyenne_boot = if (length(valid)) mean(valid) else NA_real_,
      ET_boot = if (length(valid) > 1L) stats::sd(valid) else NA_real_,
      B_valides = length(valid), LR_negatifs = sum(valid < 0),
      N_depasse = sum(valid >= lr_obs),
      p = p
    )
    if (stop_first && p >= alpha) break
  }
  do.call(rbind, out)
}

# ---------------------------------------------------------------------
# Formatage d'une valeur p
# ---------------------------------------------------------------------
lca_fmt_p <- function(p, digits = 4) {
  vapply(p, function(x) {
    if (is.na(x)) return("—")
    if (x < 10^-digits) return(paste0("< ", format(10^-digits, scientific = FALSE)))
    formatC(x, format = "f", digits = digits)
  }, character(1))
}

# Tableau HTML simple (texte lisible, sans défilement horizontal inutile)
lca_html_table <- function(df, highlight = NULL) {
  shiny::tags$table(
    class = "table table-striped table-hover table-bordered",
    style = "font-size: 1rem;",
    shiny::tags$thead(shiny::tags$tr(lapply(names(df), shiny::tags$th))),
    shiny::tags$tbody(lapply(seq_len(nrow(df)), function(i) {
      # Bootstrap 5 colore les cellules (td), pas la ligne : le surlignage
      # est donc appliqué à chaque cellule.
      hl <- !is.null(highlight) && isTRUE(highlight[i])
      shiny::tags$tr(
        lapply(df[i, , drop = TRUE], function(v) shiny::tags$td(
          style = if (hl) "background-color: #fff3cd; font-weight: 600;" else NULL,
          as.character(v)))
      )
    }))
  )
}

# Probabilités postérieures et classe modale (une ligne par observation
# analysée). Remplace predict() de poLCAExtra.
lca_predict <- function(model) {
  post <- as.data.frame(model$posterior)
  K <- ncol(post)
  pred <- if (K == 1L) rep(1L, nrow(post)) else as.integer(model$predclass)
  out <- cbind(post, pred)
  colnames(out) <- c(paste0("Pr(Classe ", seq_len(K), ")"), "Classe")
  out
}

# =====================================================================
# Lot B — Covariables : analyse en trois étapes (tseLCA)
# =====================================================================

# Appariement optimal (programmation dynamique sur les sous-ensembles) :
# minimise la somme des coûts; renvoie map[ligne] = colonne.
lca_solve_assignment <- function(cost) {
  n <- nrow(cost)
  if (n == 1L) return(1L)
  n_states <- bitwShiftL(1L, n)
  dp <- rep(Inf, n_states); pm <- rep(NA_integer_, n_states); pc <- rep(NA_integer_, n_states)
  dp[1] <- 0
  for (mask in 0:(n_states - 1L)) {
    if (!is.finite(dp[mask + 1L])) next
    row <- sum(as.integer(intToBits(mask))[seq_len(n)]) + 1L
    if (row > n) next
    for (col in seq_len(n)) {
      bit <- bitwShiftL(1L, col - 1L)
      if (bitwAnd(mask, bit) == 0L) {
        nm <- bitwOr(mask, bit)
        v <- dp[mask + 1L] + cost[row, col]
        if (v < dp[nm + 1L]) { dp[nm + 1L] <- v; pm[nm + 1L] <- mask; pc[nm + 1L] <- col }
      }
    }
  }
  map <- integer(n); mask <- n_states - 1L
  for (row in n:1L) { map[row] <- pc[mask + 1L]; mask <- pm[mask + 1L] }
  map
}

# Profils poLCA dans la disposition de mPhi (tseLCA) : une ligne
# P(Y = 2e catégorie | C) par indicateur binaire, toutes les catégories
# pour un indicateur polytomique.
lca_phi_layout <- function(model, vars) {
  blocks <- lapply(seq_along(vars), function(j) {
    pr <- model$probs[[vars[j]]]
    if (is.null(pr)) pr <- model$probs[[j]]
    if (ncol(pr) == 2L) matrix(pr[, 2L], nrow = 1L) else t(pr)
  })
  do.call(rbind, blocks)
}

# Correspondance classes tseLCA -> classes poLCA par la proximité des
# profils; renvoie aussi l'écart maximal entre profils appariés.
lca_match_tse <- function(tse_phi, model, vars) {
  po_phi <- lca_phi_layout(model, vars)
  if (!identical(dim(po_phi), dim(tse_phi))) {
    stop("Les profils poLCA et tseLCA n'ont pas les mêmes dimensions.")
  }
  K <- ncol(tse_phi)
  d <- matrix(NA_real_, K, K)
  for (t in seq_len(K)) for (k in seq_len(K)) d[t, k] <- mean((tse_phi[, t] - po_phi[, k])^2)
  map <- lca_solve_assignment(d)
  list(map = map,
       max_diff = max(abs(tse_phi - po_phi[, map, drop = FALSE])))
}

# Lignes de coefficients : constante et covariables
lca_coef_rows <- function(est, covariates) {
  rn <- rownames(est)
  if (is.null(rn)) rn <- c("(Intercept)", covariates)[seq_len(nrow(est))]
  rn[!(rn %in% covariates)] <- "Constante"
  rn
}

# Réexprime les coefficients tseLCA (référence : classe tseLCA 1) par
# rapport à une classe de référence choisie, dans la numérotation poLCA.
# Pour une classe cible t et la référence r : beta = G[, t] - G[, r],
# où G[, 1] = 0. La matrice de covariance suit par L V L'.
lca_cov_contrasts <- function(est, V, class_map, ref_po, covariates) {
  est <- as.matrix(est)
  p <- nrow(est); K <- ncol(est) + 1L
  tse_cols <- suppressWarnings(as.integer(sub("^C", "", colnames(est))))
  if (anyNA(tse_cols) || length(tse_cols) != K - 1L) tse_cols <- 2:K
  idx <- function(t, i) {          # position de (classe t, ligne i) dans vec(est)
    j <- match(t, tse_cols)
    if (is.na(j)) NA_integer_ else (j - 1L) * p + i
  }
  r <- match(ref_po, class_map)    # classe tseLCA de référence
  rows <- lca_coef_rows(est, covariates)
  targets_po <- setdiff(seq_len(K), ref_po)
  L <- matrix(0, nrow = length(targets_po) * p, ncol = length(est))
  b <- numeric(nrow(L)); lab <- character(nrow(L)); par <- character(nrow(L)); tgt <- integer(nrow(L))
  m <- 0L
  for (kpo in targets_po) {
    t <- match(kpo, class_map)
    for (i in seq_len(p)) {
      m <- m + 1L
      it <- idx(t, i); ir <- idx(r, i)
      if (!is.na(it)) L[m, it] <- L[m, it] + 1
      if (!is.na(ir)) L[m, ir] <- L[m, ir] - 1
      b[m] <- sum(L[m, ] * as.vector(est))
      lab[m] <- paste0("Classe ", kpo, " vs classe ", ref_po)
      par[m] <- rows[i]; tgt[m] <- kpo
    }
  }
  Vn <- L %*% V %*% t(L)
  se <- sqrt(pmax(diag(Vn), 0))
  z <- b / se
  data.frame(Comparaison = lab, Cible = tgt, Parametre = par, b = b, ES = se, z = z,
             p = 2 * stats::pnorm(abs(z), lower.tail = FALSE),
             RC = exp(b), RC_inf = exp(b - 1.96 * se), RC_sup = exp(b + 1.96 * se),
             stringsAsFactors = FALSE)
}

# Matrice complète G (lignes : constante + covariables; colonnes : classes
# poLCA 1..K), référence = classe poLCA ref_po (colonne nulle).
lca_cov_G <- function(contr, K, ref_po, rows) {
  G <- matrix(0, nrow = length(rows), ncol = K, dimnames = list(rows, NULL))
  for (k in setdiff(seq_len(K), ref_po)) {
    sub <- contr[contr$Cible == k, ]
    G[sub$Parametre, k] <- sub$b
  }
  G
}

# Probabilités d'appartenance prédites P(C = k | z) (logit multinomial)
lca_softmax_probs <- function(Z, G) {
  eta <- Z %*% G
  eta <- eta - apply(eta, 1, max)
  ex <- exp(eta)
  ex / rowSums(ex)
}

# Approche naïve : régression multinomiale sur les classes modales
# (ignore l'erreur de classification; sert de point de comparaison).
lca_naive_multinom <- function(predclass, covdata, ref_po) {
  d <- covdata
  d$.classe <- stats::relevel(factor(predclass), ref = as.character(ref_po))
  ok <- stats::complete.cases(d)
  f <- stats::as.formula(paste(".classe ~", paste(names(covdata), collapse = " + ")))
  fit <- nnet::multinom(f, data = d[ok, , drop = FALSE], trace = FALSE)
  co <- summary(fit)$coefficients
  se <- summary(fit)$standard.errors
  if (is.null(dim(co))) {               # deux classes : vecteurs
    co <- matrix(co, nrow = 1, dimnames = list(levels(d$.classe)[2], names(co)))
    se <- matrix(se, nrow = 1, dimnames = dimnames(co))
  }
  out <- list()
  for (k in rownames(co)) for (v in colnames(co)) {
    out[[length(out) + 1L]] <- data.frame(
      Cible = as.integer(k), Parametre = if (v == "(Intercept)") "Constante" else v,
      b_naif = co[k, v], ES_naif = se[k, v], stringsAsFactors = FALSE)
  }
  do.call(rbind, out)
}

# =====================================================================
# Lot C — Compléments pédagogiques
# =====================================================================

# Critères d'information (N = nombre d'observations analysées, comme
# pour le BIC de poLCA). CAIC = -2LL + p (ln N + 1) (Bozdogan, 1987);
# saBIC = -2LL + p ln((N + 2) / 24) (Sclove, 1987); AIC3 = -2LL + 3p.
lca_ic <- function(model) {
  ll <- model$llik; p <- model$npar; n <- model$N
  c(AIC = -2 * ll + 2 * p,
    BIC = -2 * ll + p * log(n),
    saBIC = -2 * ll + p * log((n + 2) / 24),
    CAIC = -2 * ll + p * (log(n) + 1),
    AIC3 = -2 * ll + 3 * p)
}

# Probabilités postérieures moyennes par classe modale (AvePP) et cote
# de classification correcte (OCC, Nagin 2005) :
#   AvePP[k, j] = moyenne de P(C = j | y) chez les observations assignées à k;
#   OCC_k = [AvePP_kk / (1 - AvePP_kk)] / [P_k / (1 - P_k)].
lca_avepp <- function(model) {
  post <- as.matrix(model$posterior)
  K <- ncol(post)
  if (K < 2L) return(NULL)
  cl <- as.integer(model$predclass)
  M <- matrix(NA_real_, K, K)
  n <- integer(K)
  for (k in seq_len(K)) {
    rows <- which(cl == k)
    n[k] <- length(rows)
    if (length(rows)) M[k, ] <- colMeans(post[rows, , drop = FALSE])
  }
  d <- diag(M)
  occ <- (d / (1 - d)) / (model$P / (1 - model$P))
  list(avepp = M, n = n, diag = d, occ = occ)
}

# Appariement des classes estimées aux classes génératrices d'une
# simulation, par proximité des profils de réponse. sim_probs : liste
# (un élément par item, dans l'ordre Y1, Y2, ...) de matrices
# classes génératrices x catégories. Renvoie map[k_est] = k_gen.
lca_align_to_truth <- function(model, sim_probs, vars) {
  K <- lca_k(model)
  item_idx <- suppressWarnings(as.integer(sub("^Y", "", vars)))
  if (anyNA(item_idx) || any(item_idx > length(sim_probs))) return(NULL)
  if (nrow(sim_probs[[1]]) != K) return(NULL)
  cost <- matrix(0, K, K)
  for (j in seq_along(vars)) {
    est <- model$probs[[j]]; gen <- sim_probs[[item_idx[j]]]
    if (ncol(est) != ncol(gen)) {        # catégorie jamais observée
      gen <- gen[, seq_len(min(ncol(gen), ncol(est))), drop = FALSE]
      est <- est[, seq_len(ncol(gen)), drop = FALSE]
    }
    for (k in seq_len(K)) for (g in seq_len(K)) cost[k, g] <- cost[k, g] + sum((est[k, ] - gen[g, ])^2)
  }
  lca_solve_assignment(cost)
}

# =====================================================================
# Séparation des classes dans la simulation (décembre 2026)
# =====================================================================
# "random" : profils tirés au hasard par poLCA.simdata (comportement
# d'origine). Sinon, chaque classe a une catégorie dominante par item,
# de probabilité q (bien séparées 0,90; moyennement 0,75; peu séparées
# 0,60, ± 0,03), le reste étant réparti également entre les autres
# catégories. Les catégories dominantes sont tirées de sorte que deux
# classes diffèrent sur au moins un tiers des items.
lca_separation_q <- c(high = 0.90, medium = 0.75, low = 0.60)

lca_sim_probs <- function(K, nresp, separation) {
  J <- length(nresp)
  q0 <- lca_separation_q[[separation]]
  min_diff <- max(1L, floor(J / 3))
  for (attempt in 1:2000) {
    D <- sapply(nresp, function(C) sample.int(C, K, replace = K > C))
    D <- matrix(D, nrow = K)
    ok <- TRUE
    if (K > 1) for (a in 1:(K - 1)) for (b in (a + 1):K) {
      if (sum(D[a, ] != D[b, ]) < min_diff) ok <- FALSE
    }
    if (ok) break
  }
  lapply(seq_len(J), function(j) {
    C <- nresp[j]
    t(vapply(seq_len(K), function(k) {
      q <- q0 + stats::runif(1, -0.03, 0.03)
      pr <- rep((1 - q) / (C - 1), C)
      pr[D[k, j]] <- q
      pr
    }, numeric(C)))
  })
}

# Probabilités postérieures calculées avec les VRAIS paramètres de la
# simulation : elles donnent le meilleur classement possible (plafond).
#   prior : matrice N x K (probabilités a priori de chaque observation).
lca_true_posterior <- function(y, probs, prior) {
  N <- nrow(y); K <- ncol(prior)
  logp <- log(prior)
  for (j in seq_along(probs)) {
    yj <- y[[j]]
    for (k in seq_len(K)) {
      v <- log(probs[[j]][k, ])[yj]
      v[is.na(v)] <- 0
      logp[, k] <- logp[, k] + v
    }
  }
  logp <- logp - apply(logp, 1, max)
  post <- exp(logp)
  post / rowSums(post)
}
