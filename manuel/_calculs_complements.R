# =====================================================================
# Manuel LatentClass — calculs complémentaires (chapitres 8 et 10)
# =====================================================================
# Fichier séparé de _calculs.R pour ne pas invalider les calculs déjà
# mis en cache (fil rouge, expériences, BLRT). Chaque fonction est appelée
# sans argument par charger(), pour que son corps fasse partie de la clé.

# Dépendance locale volontaire : on ajoute au fil rouge un septième
# indicateur, Y7, qui recopie Y6 dans 85 % des cas (réponse au hasard
# sinon). Y6 et Y7 restent donc associés même à l'intérieur des classes.
calculer_dependance <- function() {
  fr <- FIL_ROUGE
  sim <- lca_book_simulate(fr$N, fr$J, fr$C, fr$K, fr$n_cov, 0, "random", fr$seed_sim)
  d <- sim$data
  set.seed(20261216)
  copie <- stats::runif(nrow(d)) < 0.85
  d$Y7 <- ifelse(copie, d$Y6, sample(1:2, nrow(d), replace = TRUE))
  vars <- c(sim$vars, "Y7")
  prep <- lca_book_prepare(d, vars)
  models <- lca_book_fit(prep, vars, 5, fr$n_starts, fr$max_iter, fr$seed_est)
  tab <- lca_book_fit_table(models)
  adm <- which(tab$converge & tab$ddl >= 0)
  best <- tab$K[adm][which.min(tab$BIC[adm])]
  list(table = tab, bic_best = best,
       bvr3 = lca_bvr(models[["3"]], prep$data, vars),
       bvr_best = lca_bvr(models[[as.character(best)]], prep$data, vars),
       P_best = models[[as.character(best)]]$P,
       p2_best = t(sapply(models[[as.character(best)]]$probs, function(p) p[, 2])),
       accord = mean(d$Y6 == d$Y7))
}

# ---------------------------------------------------------------------
# Covariables : correction ML en trois étapes (Vermunt, 2010)
# ---------------------------------------------------------------------
# Implémentation autonome, indépendante de tseLCA, pour les expériences
# du manuel. D[t, s] = P(W = s | C = t), estimé à partir des probabilités
# postérieures et de l'affectation modale W. On maximise ensuite
# sum_i log sum_t pi_t(z_i; b) D[t, w_i].
lca_ml3step <- function(post, w, Z, ref = 1L) {
  K <- ncol(post)
  D <- t(sapply(seq_len(K), function(t)
    tapply(post[, t], factor(w, levels = 1:K), sum))) / colSums(post)
  D[is.na(D)] <- 0
  Zm <- cbind(1, as.matrix(Z)); p <- ncol(Zm); others <- setdiff(1:K, ref)
  nll <- function(th) {
    G <- matrix(0, p, K); G[, others] <- matrix(th, p)
    eta <- Zm %*% G; eta <- eta - apply(eta, 1, max)
    pi <- exp(eta) / rowSums(exp(eta))
    -sum(log(rowSums(pi * t(D[, w, drop = FALSE]))))
  }
  o <- stats::optim(rep(0, p * (K - 1)), nll, method = "BFGS", hessian = TRUE,
                    control = list(maxit = 500, reltol = 1e-10))
  se <- sqrt(pmax(diag(solve(o$hessian)), 0))
  data.frame(Cible = rep(others, each = p), Parametre = rep(c("Constante", colnames(Z)), K - 1),
             b = o$par, ES = se)
}

lca_naive_coefs <- function(w, Z, ref = 1L) {
  d <- data.frame(Z, .c = stats::relevel(factor(w), ref = as.character(ref)))
  fit <- nnet::multinom(.c ~ ., data = d, trace = FALSE)
  co <- summary(fit)$coefficients; se <- summary(fit)$standard.errors
  if (is.null(dim(co))) stop("une classe modale est vide")
  data.frame(Cible = rep(as.integer(rownames(co)), each = ncol(co)),
             Parametre = rep(c("Constante", colnames(Z)), nrow(co)),
             b = as.vector(t(co)), ES = as.vector(t(se)))
}

# Fil rouge : naïf, ML en trois étapes et vrais effets, dans la
# numérotation des classes estimées (celle de l'application).
calculer_covariables_fil_rouge <- function() {
  fil <- charger("fil_rouge", calculer_fil_rouge)
  m <- fil$models[["3"]]; map <- fil$truth$map      # classe estimée k -> générateur map[k]
  Z <- fil$prep$data[, "X1", drop = FALSE]
  B <- cbind(0, fil$sim$b)                           # colonnes : classes génératrices 1..3
  Bk <- B[, map, drop = FALSE]; Bk <- Bk - Bk[, 1]   # référence : classe estimée 1
  vrai <- data.frame(Cible = rep(2:3, each = 2), Parametre = rep(c("Constante", "X1"), 2),
                     b = as.vector(Bk[, 2:3]))
  list(map = map, naif = lca_naive_coefs(m$predclass, Z),
       ml = lca_ml3step(m$posterior, m$predclass, Z), vrai = vrai)
}

# Monte Carlo : biais de l'approche naïve selon la séparation
calculer_mc_covariables <- function(R = 100, N = 1000) {
  b <- matrix(c(0, -1, 1, -1), 2)
  res <- list()
  for (sep in c("high", "medium", "low")) {
    set.seed(20261217)
    for (r in seq_len(R)) {
      pr <- lca_sim_probs(3, rep(2, 6), sep)
      s <- poLCA::poLCA.simdata(N = N, ndv = 6, nresp = rep(2, 6), nclass = 3,
                                probs = pr, b = b, niv = 1)
      d <- s$dat; f <- cbind(Y1, Y2, Y3, Y4, Y5, Y6) ~ 1
      m <- poLCA::poLCA(f, d, nclass = 3, probs.start = s$probs, maxiter = 2000,
                        verbose = FALSE, calc.se = FALSE)
      Z <- d[, "X1", drop = FALSE]
      ent <- lca_entropy(m)
      nv <- tryCatch(lca_naive_coefs(m$predclass, Z), error = function(e) NULL)
      ml <- tryCatch(lca_ml3step(m$posterior, m$predclass, Z), error = function(e) NULL)
      if (is.null(nv) || is.null(ml)) next
      sel <- nv$Parametre == "X1"
      res[[length(res) + 1L]] <- data.frame(sep = sep, r = r, entropie = ent,
        Cible = nv$Cible[sel], naif = nv$b[sel], ml = ml$b[ml$Parametre == "X1"],
        es_naif = nv$ES[sel], es_ml = ml$ES[ml$Parametre == "X1"])
    }
  }
  out <- do.call(rbind, res)
  out$vrai <- -1
  out
}

# ---------------------------------------------------------------------
# Chapitre 5 : diagrammes d'évolution des classes (raffinement et
# réorganisation). Mêmes réglages que les captures de l'application :
# N = 1000, 6 items binaires, sans covariable, 1 à 5 classes, 20 départs.
# Continuité K -> K+1 : part des observations dont la classe de la
# solution K+1 provient de sa classe « parente » principale.
# ---------------------------------------------------------------------
calculer_transitions <- function() {
  scen <- list(raffinement = list(K = 3, sep = "high", seed = 20261215),
               reorganisation = list(K = 4, sep = "medium", seed = 101))
  lapply(scen, function(sc) {
    sim <- lca_book_simulate(1000, 6, 2, sc$K, 0, 0, sc$sep, sc$seed)
    prep <- lca_book_prepare(sim$data, sim$vars)
    ms <- lca_book_fit(prep, sim$vars, 5, 20, 1000, 20261215)
    tab <- lca_book_fit_table(ms)
    adm <- which(tab$converge & tab$ddl >= 0)
    cont <- sapply(1:4, function(k) {
      t <- table(ms[[k]]$predclass, ms[[k + 1]]$predclass)
      sum(apply(t, 2, max)) / sum(t)
    })
    list(settings = sc, table = tab, bic_best = tab$K[adm][which.min(tab$BIC[adm])],
         continuite = cont, entropie = tab$entropie, petite = tab$petite)
  })
}
