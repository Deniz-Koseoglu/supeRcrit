#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#Categorical (qualitative) factors in doe_analyze(): detection, sum-to-zero (effect) coding,
#model terms, hierarchy, per-level canonical analysis / optimisation and prediction helpers.
#
#Coding: a categorical factor with k levels L1..Lk is represented by k-1 numeric contrast columns
#(sum-to-zero / effect coding with the FIRST level as the "all -1" level): L1 -> (-1, ..., -1),
#L(j+1) -> unit vector e_j. For two levels this is the familiar -1/+1 coding (L1 = -1, L2 = +1).
#The first contrast column keeps the factor's letter (e.g. "D"); further columns of the same factor
#get unused lower-case letters (e.g. "d") so that the single-character term conventions of the
#doe_analyze() workflow ("AD", "Ad", ...) keep working. Coefficients are labelled "D[<level>]".
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#Internal: effect-coding contrast matrix (k rows, k-1 columns)
.doe_cat_contr <- function(k) {
  if(k == 2) return(matrix(c(-1, 1), ncol = 1))
  rbind(rep(-1, k - 1), diag(k - 1))
}

#Internal: is a column non-numeric (character/factor values that do not convert to numbers)?
.doe_cat_nonnum <- function(v) {
  if(is.numeric(v)) return(FALSE)
  vv <- v[!is.na(v)]
  if(length(vv) == 0) return(FALSE)
  any(is.na(suppressWarnings(as.numeric(as.character(vv)))))
}

#Internal: detect / resolve categorical factors of a DoE data.frame. Returns NULL (no categorical factors) or a named
#list (by coded letter) of factor descriptions: letter, name (uncoded column or letter), levels, contrast matrix,
#contrast columns, coefficient labels, per-run level index and the coded value of each level.
.doe_cat_detect <- function(doe, uc_facs = NA, cat_facs = "auto") {
  if(is.null(cat_facs) || isFALSE(cat_facs) || (length(cat_facs) == 1 && (is.na(cat_facs) || cat_facs %in% c("none", "")))) return(NULL)
  c_facs <- LETTERS[LETTERS %in% colnames(doe)]
  if(length(c_facs) == 0) return(NULL)
  has_uc <- is.character(uc_facs) && !any(is.na(uc_facs)) && length(uc_facs) == length(c_facs)
  ucol <- function(L) if(has_uc) uc_facs[match(L, c_facs)] else NA_character_
  if(isTRUE(cat_facs) || identical(cat_facs, "auto")) {
    lets <- c_facs[vapply(c_facs, function(L) {
      u <- ucol(L)
      .doe_cat_nonnum(doe[[L]]) || (!is.na(u) && u %in% colnames(doe) && .doe_cat_nonnum(doe[[u]]))
    }, logical(1))]
  } else {
    cat_facs <- unique(as.character(cat_facs))
    lets <- vapply(cat_facs, function(f) {
      if(f %in% c_facs) return(f)
      if(has_uc && f %in% uc_facs) return(c_facs[match(f, uc_facs)])
      stop("Categorical factor '", f, "' was not found among the coded (", paste0(c_facs, collapse = ", "), ") or uncoded factor names!")
    }, character(1), USE.NAMES = FALSE)
    lets <- unique(lets)
  }
  if(length(lets) == 0) return(NULL)
  lets <- c_facs[c_facs %in% lets]

  #Pool of single characters for the extra contrast columns (lower-case letters unused in the data)
  pool <- setdiff(letters, colnames(doe))
  out <- list()
  for(L in lets) {
    u <- ucol(L)
    src <- if(!is.na(u) && u %in% colnames(doe)) doe[[u]] else doe[[L]]
    lab <- as.character(src)
    if(any(is.na(lab))) stop("Categorical factor '", L, "' contains missing values!")
    cnum <- suppressWarnings(as.numeric(as.character(doe[[L]])))
    if(is.factor(src)) {
      lv <- levels(droplevels(src))
    } else {
      ul <- unique(lab)
      if(!anyNA(cnum) && !(!is.na(u) && identical(u, L))) {
        #Order levels by their coded value (e.g. -1 -> first level, +1 -> second)
        mc <- vapply(ul, function(l) mean(cnum[lab == l]), numeric(1))
        lv <- ul[order(mc)]
      } else {
        nl <- suppressWarnings(as.numeric(ul))
        lv <- if(!anyNA(nl)) ul[order(nl)] else sort(ul)
      }
    }
    k <- length(lv)
    if(k < 2) stop("Categorical factor '", L, "' must have at least 2 levels!")
    if(k > 10) stop("Categorical factor '", L, "' has ", k, " levels; at most 10 are supported!")
    need <- k - 2
    extra <- character(0)
    if(need > 0) {
      pref <- intersect(tolower(L), pool)
      cand <- c(pref, setdiff(rev(pool), pref))
      if(length(cand) < need) stop("Too many categorical contrasts to encode!")
      extra <- cand[seq_len(need)]
      pool <- setdiff(pool, extra)
    }
    cols <- c(L, extra)
    C <- .doe_cat_contr(k)
    dimnames(C) <- list(lv, cols)
    idx <- match(lab, lv)
    #Coded value representing each level (for Trad_Opt tables): mean coded value when the coded column is numeric
    cv <- if(!anyNA(cnum)) vapply(seq_len(k), function(j) mean(cnum[idx == j]), numeric(1)) else seq(-1, 1, length.out = k)
    out[[L]] <- list(letter = L, name = if(is.na(u)) L else u, uncoded = u, levels = lv, contrast = C, cols = cols,
                     labels = paste0(L, "[", lv[-1], "]"), index = idx, coded_values = stats::setNames(cv, lv))
  }
  out
}

#Internal: contrast-column values (named numeric) for one level per categorical factor (named character/index vector)
.doe_cat_cvals <- function(cat_info, sel) {
  vals <- c()
  for(L in names(cat_info)) {
    ci <- cat_info[[L]]
    s <- sel[[L]]
    j <- if(is.numeric(s)) as.integer(s) else match(as.character(s), ci[["levels"]])
    if(length(j) != 1 || is.na(j)) stop("Unknown level '", s, "' of categorical factor '", L, "' (levels: ", paste0(ci[["levels"]], collapse = ", "), ")!")
    vals <- c(vals, stats::setNames(ci[["contrast"]][j, ], ci[["cols"]]))
  }
  vals
}

#Internal: all level combinations of the categorical factors (data.frame of level names, one column per letter)
.doe_cat_combos <- function(cat_info) {
  g <- expand.grid(lapply(cat_info, function(ci) ci[["levels"]]), KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
  colnames(g) <- names(cat_info)
  g
}

#Internal: label of a level combination ("D=Ethanol, E=Brazil")
.doe_cat_key <- function(row) paste0(names(row), "=", unlist(row), collapse = ", ")

#Internal: model-term table (data/formula/label/group) for numeric factors 'num' plus categorical factors
.doe_cat_effs <- function(num, cat_info, mod_order) {
  rows <- list()
  add <- function(data, label, group) {
    ch <- strsplit(data, "")[[1]]
    fml <- if(length(ch) == 1) data else if(ch[1] == ch[2]) paste0("I(", ch[1], "^2)") else paste0("I(", ch[1], "*", ch[2], ")")
    rows[[length(rows) + 1]] <<- data.frame(data = data, formula = fml, label = label, group = group, stringsAsFactors = FALSE)
  }
  for(f in num) add(f, f, f)
  for(L in names(cat_info)) for(j in seq_along(cat_info[[L]][["cols"]])) add(cat_info[[L]][["cols"]][j], cat_info[[L]][["labels"]][j], L)
  if(mod_order > 1) {
    if(length(num) > 1) for(pr in utils::combn(num, 2, simplify = FALSE)) add(paste0(pr, collapse = ""), paste0(pr, collapse = "*"), paste0(pr, collapse = ""))
    for(f in num) for(L in names(cat_info)) {
      ci <- cat_info[[L]]
      for(j in seq_along(ci[["cols"]])) add(paste0(f, ci[["cols"]][j]), paste0(f, "*", ci[["labels"]][j]), paste0(f, ":", L))
    }
    if(length(cat_info) > 1) for(pr in utils::combn(names(cat_info), 2, simplify = FALSE)) {
      c1 <- cat_info[[pr[1]]]
      c2 <- cat_info[[pr[2]]]
      for(j1 in seq_along(c1[["cols"]])) for(j2 in seq_along(c2[["cols"]]))
        add(paste0(c1[["cols"]][j1], c2[["cols"]][j2]), paste0(c1[["labels"]][j1], "*", c2[["labels"]][j2]), paste0(pr[1], ":", pr[2]))
    }
    if(mod_order == 2) for(f in num) add(paste0(f, f), paste0(f, "^2"), paste0(f, f))
  }
  effs <- do.call(rbind, rows)
  rownames(effs) <- NULL
  effs
}

#Internal: doe_prep() equivalent for designs with categorical factors
.doe_cat_prep <- function(doe, time_var, resp_var, uc_facs, which_facs, mod_order, cat_info) {
  if(!is.data.frame(doe)) stop("Input DOE results 'doe' must be a data frame!")
  if(!any(c("coded", "uncoded") %in% which_facs) | length(which_facs) != 1) stop("Argument 'which_facs' must be one of: 'coded', 'uncoded'!")
  if(mod_order < 1 | mod_order > 2) stop("Argument 'mod_order' must be a numeric value equal to one of: 1, 1.5, or 2!")
  if(!all(c(time_var, resp_var) %in% colnames(doe))) stop("The order ('time_var') and response ('resp_var') variable column names must be present in the input 'doe'!")
  c_facs <- LETTERS[LETTERS %in% colnames(doe)]
  has_uc <- is.character(uc_facs) && !any(is.na(uc_facs))
  if(has_uc && length(c_facs) != length(uc_facs)) stop("The length of coded factors must be equal to that of uncoded factors (if these are provided)!")
  if(which_facs == "uncoded" && !has_uc) stop("Uncoded factors were not provided!")
  if(has_uc && !all(uc_facs %in% colnames(doe))) stop("Some or all uncoded factor names were not found in the 'doe' input data!")
  all_facs <- if(has_uc) list(coded = c_facs, uncoded = uc_facs) else list(coded = c_facs)
  num <- setdiff(c_facs, names(cat_info))
  minput_df <- doe[, c(time_var, resp_var), drop = FALSE]
  colnames(minput_df) <- c(time_var, resp_var)
  for(f in num) {
    v <- if(which_facs == "coded") doe[[f]] else doe[[uc_facs[match(f, c_facs)]]]
    v <- suppressWarnings(as.numeric(v))
    if(anyNA(v)) stop("Numeric factor '", f, "' contains non-numeric or missing values! Mark it as categorical via 'cat_facs'.")
    minput_df[[f]] <- v
  }
  for(L in names(cat_info)) {
    ci <- cat_info[[L]]
    for(j in seq_along(ci[["cols"]])) minput_df[[ci[["cols"]][j]]] <- ci[["contrast"]][ci[["index"]], j]
  }
  all_effs <- .doe_cat_effs(num, cat_info, mod_order)
  for(d in all_effs[nchar(all_effs[, "data"]) == 2, "data"]) {
    ch <- strsplit(d, "")[[1]]
    minput_df[[d]] <- minput_df[[ch[1]]] * minput_df[[ch[2]]]
  }
  main_cols <- c(num, unlist(lapply(cat_info, function(ci) ci[["cols"]]), use.names = FALSE))
  owner <- stats::setNames(c(num, unlist(lapply(cat_info, function(ci) rep(ci[["letter"]], length(ci[["cols"]]))), use.names = FALSE)), main_cols)
  list(orig_df = doe, minput_df = minput_df, all_facs = all_facs, all_effs = all_effs, num = num, main_cols = main_cols, owner = owner)
}

#Internal: complete term groups (all contrasts of a categorical term together) and apply the hierarchy principle
#(main effects of every factor in a retained interaction/quadratic). Same output layout as doe_hrp().
.doe_cat_hrp <- function(effs, universe) {
  sel_groups <- unique(effs[, "group"])
  facs_of <- function(g) unique(if(grepl(":", g, fixed = TRUE)) strsplit(g, ":", fixed = TRUE)[[1]] else strsplit(g, "")[[1]])
  needed <- unique(unlist(lapply(sel_groups, facs_of)))
  groups <- union(sel_groups, intersect(needed, universe[, "group"]))
  new_effs <- universe[universe[, "group"] %in% groups, , drop = FALSE]
  added <- new_effs[!new_effs[, "data"] %in% effs[, "data"], , drop = FALSE]
  list(old_effs = effs, new_effs = new_effs, added_effs = added)
}

#Internal: per-column coefficient vector of a doe_analyze model, named by the 'data' term codes
.doe_cat_beta <- function(model) {
  cf <- stats::coef(model)
  cn <- model[["codenames"]]
  nm <- names(cf)
  out <- c()
  for(k in seq_along(cf)) {
    if(nm[k] == "(Intercept)") next
    m <- match(gsub(" ", "", nm[k]), gsub(" ", "", cn[, "formula"]))
    if(!is.na(m) && !is.na(cf[k])) out[cn[m, "data"]] <- cf[[k]]
  }
  list(b0 = unname(cf["(Intercept)"]), beta = out)
}

#Internal: intercept / linear vector / B matrix of the numeric part at fixed categorical contrast values
.doe_cat_fold <- function(model, num_m, cvals) {
  bb <- .doe_cat_beta(model)
  beta <- bb[["beta"]]
  b0 <- bb[["b0"]]
  b <- stats::setNames(rep(0, length(num_m)), num_m)
  B <- matrix(0, length(num_m), length(num_m), dimnames = list(num_m, num_m))
  for(t in names(beta)) {
    ch <- strsplit(t, "")[[1]]
    isn <- ch %in% num_m
    v <- beta[[t]]
    if(all(!isn)) {
      b0 <- b0 + v * prod(cvals[ch])
    } else if(length(ch) == 1) {
      b[ch] <- b[ch] + v
    } else if(sum(isn) == 1) {
      b[ch[isn]] <- b[ch[isn]] + v * cvals[[ch[!isn]]]
    } else if(ch[1] == ch[2]) {
      B[ch[1], ch[1]] <- B[ch[1], ch[1]] + v
    } else {
      B[ch[1], ch[2]] <- B[ch[1], ch[2]] + v / 2
      B[ch[2], ch[1]] <- B[ch[2], ch[1]] + v / 2
    }
  }
  list(b0 = b0, b = b, B = B)
}

#Internal: model newdata from numeric values (model scale) and contrast values
.doe_cat_nd <- function(xnum, cvals, main_cols) {
  nd <- as.data.frame(as.list(c(xnum, cvals)))
  for(m in setdiff(main_cols, colnames(nd))) nd[[m]] <- 0
  nd
}

#Internal: path of steepest ascent (ridge analysis) from b and B, as in steepath(), at fixed categorical levels
.doe_cat_steepath <- function(model, b, B, cvals, num_m, uc_num, md, main_cols, respname) {
  dist <- seq(0, 5, by = 0.5)
  iden <- diag(rep(1, length(b)))
  rng <- range(eigen(B)[["values"]])
  soln <- function(gam) -0.5 * solve(B - gam * iden, b)
  deldist <- function(gam, d) sqrt(sum(soln(gam)^2)) - d
  find.pt <- function(d, bd) if(abs(d) < 0.01) 0 * b else soln(stats::uniroot(deldist, bd, d)[["root"]])
  incr.out <- function(bd, inc, mind) { while(deldist(bd, mind) > 0) { bd <- bd + inc; inc <- 2 * inc }; bd }
  bds <- c(rng[2] + 0.001, incr.out(rng[2] + 5, 2, 0.5))
  path <- t(sapply(dist, find.pt, bds))
  if(length(b) == 1) path <- matrix(path, ncol = 1)
  colnames(path) <- num_m
  path <- as.data.frame(round(path, 3))
  yhat <- stats::predict(model, newdata = cbind.data.frame(path, .doe_cat_nd(c(), cvals, setdiff(main_cols, num_m))[rep(1, nrow(path)), , drop = FALSE]))
  path[[respname]] <- unname(yhat)
  for(i in seq_along(num_m)) path <- path[path[, i] >= min(md[, num_m[i]]) & path[, i] <= max(md[, num_m[i]]), , drop = FALSE]
  lvls <- as.data.frame(lapply(seq_along(num_m), function(x) {
    res <- unique(md[, c(num_m[x], uc_num[x])])
    stats::approx(x = res[, 1], y = res[, 2], xout = path[, x], method = "linear")[["y"]]
  }))
  colnames(lvls) <- uc_num
  cbind.data.frame(lvls, path)
}

#Internal: augmented summary (aug_sum() equivalent) for models with categorical factors, including canonical analysis
#and steepest ascent per level combination of the categorical factors and the conventional optimisation (Trad_Opt).
.doe_cat_sum <- function(model, cat_info, prep, doe, uc_facs, which_facs, resp_var, thres_coeff = 0.1, bc_lam = NULL) {
  SUMM <- withCallingHandlers(summary(model), warning = function(w) {
    if(!is.null(model[["block_df"]]) && grepl("residual degrees of freedom", conditionMessage(w))) invokeRestart("muffleWarning")
  })
  bt <- function(v) if(is.null(bc_lam)) v else .doe_bc_inv(v, bc_lam)
  nm <- model[["codenames"]][, "data"]
  num_all <- prep[["num"]]
  main_cols <- prep[["main_cols"]]
  num_m <- num_all[num_all %in% nm]
  c_facs <- prep[["all_facs"]][["coded"]]
  has_uc <- is.character(uc_facs) && !any(is.na(uc_facs))
  uc_num <- if(has_uc) uc_facs[match(num_m, c_facs)] else rep(NA_character_, length(num_m))
  cat_m <- cat_info[vapply(cat_info, function(ci) any(grepl(paste0("[", paste0(ci[["cols"]], collapse = ""), "]"), nm)), logical(1))]
  combos <- if(length(cat_m) > 0) .doe_cat_combos(cat_m) else data.frame(row.names = 1)
  ncomb <- max(1, nrow(combos))
  all_cvals <- function(r) {
    sel <- lapply(cat_info, function(ci) 1L)
    if(length(cat_m) > 0) for(L in names(cat_m)) sel[[L]] <- combos[r, L]
    .doe_cat_cvals(cat_info, sel)
  }
  avg_cvals <- stats::setNames(rep(0, length(main_cols) - length(num_all)), setdiff(main_cols, num_all))

  #Model order of the numeric part
  B0 <- .doe_cat_fold(model, num_m, avg_cvals)
  ord <- if(any(diag(B0[["B"]]) != 0)) 2 else if(any(B0[["B"]] != 0)) 1.5 else 1
  SUMM[["order"]] <- ord
  SUMM[["b"]] <- B0[["b"]]
  SUMM[["B"]] <- B0[["B"]]
  if(ord == 1 && length(B0[["b"]]) > 0 && sum(B0[["b"]]^2) > 0) SUMM[["sa_lin"]] <- B0[["b"]] / sqrt(sum(B0[["b"]]^2))
  SUMM[["codenames"]] <- nm
  if("realnames" %in% names(model)) SUMM[["realnames"]] <- model[["realnames"]]

  #Optimisation bounds (model scale) for the numeric factors
  fit_df <- model[["model"]][, num_m, drop = FALSE]
  lo <- unname(vapply(fit_df, min, numeric(1)))
  hi <- unname(vapply(fit_df, max, numeric(1)))
  coded_lo <- unname(vapply(num_m, function(f) min(as.numeric(doe[[f]])), numeric(1)))
  coded_hi <- unname(vapply(num_m, function(f) max(as.numeric(doe[[f]])), numeric(1)))
  coded_fit <- length(num_m) == 0 || (isTRUE(all.equal(lo, coded_lo)) && isTRUE(all.equal(hi, coded_hi)))

  by_level <- list()
  opt_rows <- list()
  for(r in seq_len(ncomb)) {
    cv <- all_cvals(r)
    key <- if(length(cat_m) > 0) .doe_cat_key(combos[r, , drop = FALSE]) else "all"
    lv <- if(length(cat_m) > 0) unlist(combos[r, , drop = FALSE]) else c()
    fd <- .doe_cat_fold(model, num_m, cv)
    ent <- list(levels = lv, intercept = fd[["b0"]], b = fd[["b"]], B = fd[["B"]])
    pred_at <- function(x) unname(stats::predict(model, newdata = .doe_cat_nd(x, cv, main_cols)))
    if(ord > 1 && length(num_m) > 0) {
      ca <- tryCatch({
        EA <- eigen(fd[["B"]])
        suppressMessages(canon(model, augs = list(order = ord, b = fd[["b"]], B = fd[["B"]]), threshold = thres_coeff * max(abs(EA[["values"]]))))
      }, error = function(e) NULL)
      if(!is.null(ca)) {
        ca[["predicted"]] <- bt(pred_at(ca[["xs"]]))
        if(which_facs == "coded" && has_uc) {
          dcres <- tryCatch(doe_decode(ca[["xs"]], doe, num_m, uc_num), error = function(e) NULL)
          if(!is.null(dcres)) {
            ca[["xs_decoded"]] <- dcres[["newvals"]]
            ca[["outside_range"]] <- dcres[["newvals"]] < dcres[["mins"]] | dcres[["newvals"]] > dcres[["maxes"]]
            ca[["rng"]] <- stats::setNames(cbind.data.frame(names(dcres[["olmins"]]), dcres[["olmins"]], dcres[["olmaxes"]], dcres[["mins"]], dcres[["maxes"]]),
                                           c("facs", "old_min", "old_max", "new_min", "new_max"))
          }
          sa <- tryCatch(.doe_cat_steepath(model, fd[["b"]], fd[["B"]], cv, num_m, uc_num, doe, main_cols, resp_var), error = function(e) NULL)
          if(is.data.frame(sa) && resp_var %in% colnames(sa)) sa[, resp_var] <- bt(sa[, resp_var])
          ent[["steepest_ascent"]] <- if(is.null(sa)) "Path of steepest ascent could not be estimated." else sa
        }
        ent[["canonical"]] <- ca
      }
    } else if(length(num_m) > 0 && sum(fd[["b"]]^2) > 0) {
      ent[["sa_lin"]] <- fd[["b"]] / sqrt(sum(fd[["b"]]^2))
    }

    #Conventional (bounded) optimisation of the numeric factors at this level combination
    if(length(num_m) > 0) {
      fopt <- function(p) pred_at(stats::setNames(p, num_m))
      st <- (lo + hi) / 2
      mn <- stats::optim(st, fopt, method = "L-BFGS-B", lower = lo, upper = hi, control = list(fnscale = 1))
      mx <- stats::optim(st, fopt, method = "L-BFGS-B", lower = lo, upper = hi, control = list(fnscale = -1))
      opt_rows[[r]] <- list(min_par = mn[["par"]], min = mn[["value"]], max_par = mx[["par"]], max = mx[["value"]], levels = lv)
    } else {
      v <- pred_at(c())
      opt_rows[[r]] <- list(min_par = numeric(0), min = v, max_par = numeric(0), max = v, levels = lv)
    }
    by_level[[key]] <- ent
  }

  #Trad_Opt: overall minimum and maximum over all level combinations
  mins <- vapply(opt_rows, function(o) o[["min"]], numeric(1))
  maxs <- vapply(opt_rows, function(o) o[["max"]], numeric(1))
  imin <- which.min(mins)
  imax <- which.max(maxs)
  cat_letters <- names(cat_m)
  mkrow <- function(par, lvs, val) {
    row <- as.list(stats::setNames(par, num_m))
    for(L in cat_letters) row[[L]] <- unname(cat_info[[L]][["coded_values"]][[lvs[[L]]]])
    row[[resp_var]] <- val
    as.data.frame(row, check.names = FALSE)
  }
  coded <- rbind(mkrow(opt_rows[[imin]][["min_par"]], opt_rows[[imin]][["levels"]], mins[imin]),
                 mkrow(opt_rows[[imax]][["max_par"]], opt_rows[[imax]][["levels"]], maxs[imax]))
  tradopt <- list(coded = coded)
  if(has_uc && coded_fit) {
    dec <- as.data.frame(matrix(nrow = 2, ncol = 0))
    if(length(num_m) > 0) {
      dd <- doe_decode(coded[, num_m, drop = FALSE], doe, num_m, uc_num, task = "decode")[["newvals"]]
      for(i in seq_along(num_m)) dec[[uc_num[i]]] <- dd[[num_m[i]]]
    }
    for(L in cat_letters) dec[[cat_info[[L]][["name"]]]] <- c(opt_rows[[imin]][["levels"]][[L]], opt_rows[[imax]][["levels"]][[L]])
    tradopt[["decoded"]] <- dec
  }
  if(length(cat_m) > 0) {
    bl <- combos
    for(i in seq_along(num_m)) bl[[paste0("Min_", num_m[i])]] <- vapply(opt_rows, function(o) o[["min_par"]][i], numeric(1))
    bl[[paste0("Min_", resp_var)]] <- bt(mins)
    for(i in seq_along(num_m)) bl[[paste0("Max_", num_m[i])]] <- vapply(opt_rows, function(o) o[["max_par"]][i], numeric(1))
    bl[[paste0("Max_", resp_var)]] <- bt(maxs)
    tradopt[["by_level"]] <- bl
  }
  SUMM[["tradopt"]] <- tradopt
  SUMM[["cat_by_level"]] <- by_level
  SUMM[["cat_num"]] <- num_m
  SUMM[["cat_present"]] <- cat_letters
  SUMM
}

#Internal: joint (partial) F-tests of every model term group (categorical terms over all their k-1 contrasts)
.doe_cat_term_tests <- function(model) {
  X <- stats::model.matrix(model)
  y <- stats::model.response(stats::model.frame(model))
  cn <- model[["codenames"]]
  cols <- colnames(X)
  grp_of <- vapply(cols, function(cc) {
    if(cc == "(Intercept)") return(NA_character_)
    m <- match(gsub(" ", "", cc), gsub(" ", "", cn[, "formula"]))
    if(is.na(m)) NA_character_ else cn[m, "group"]
  }, character(1))
  rss_full <- sum(stats::residuals(model)^2)
  rdf <- stats::df.residual(model)
  mse <- if(rdf > 0) rss_full / rdf else NA_real_
  gs <- unique(stats::na.omit(grp_of))
  out <- do.call(rbind, lapply(gs, function(g) {
    keep <- which(is.na(grp_of) | grp_of != g)
    rss_red <- sum(stats::lm.fit(X[, keep, drop = FALSE], y)[["residuals"]]^2)
    df <- sum(grp_of == g, na.rm = TRUE)
    ss <- max(0, rss_red - rss_full)
    fv <- (ss / df) / mse
    data.frame(Term = g, Df = df, Sum_Sq = ss, Mean_Sq = ss / df, F_value = fv,
               p_value = stats::pf(fv, df, rdf, lower.tail = FALSE), stringsAsFactors = FALSE)
  }))
  if(!is.null(out)) out <- rbind(out, data.frame(Term = "Residual", Df = rdf, Sum_Sq = rss_full, Mean_Sq = mse, F_value = NA_real_, p_value = NA_real_))
  out
}

#Internal: categorical summary (coding table, level effects, adjusted level means, per-level optima) of one model
.doe_cat_report <- function(model, msum, cat_info, prep, resp_var, bc_lam = NULL) {
  bt <- function(v) if(is.null(bc_lam)) v else .doe_bc_inv(v, bc_lam)
  bb <- .doe_cat_beta(model)
  beta <- bb[["beta"]]
  num_m <- msum[["cat_num"]]
  main_cols <- prep[["main_cols"]]
  coding <- do.call(rbind, lapply(cat_info, function(ci) {
    d <- data.frame(Factor = ci[["letter"]], Name = ci[["name"]], Level = ci[["levels"]], stringsAsFactors = FALSE)
    for(j in seq_along(ci[["cols"]])) d[[paste0("Contrast_", j)]] <- ci[["contrast"]][, j]
    d[["Column"]] <- vapply(seq_along(ci[["levels"]]), function(i) paste0(ci[["cols"]], "=", ci[["contrast"]][i, ], collapse = ", "), character(1))
    d
  }))
  rownames(coding) <- NULL
  #Model-scale centre of the numeric factors
  xc <- if(length(num_m) > 0) vapply(num_m, function(f) mean(range(model[["model"]][[f]])), numeric(1)) else c()
  effects <- do.call(rbind, lapply(cat_info, function(ci) {
    b <- vapply(ci[["cols"]], function(cc) if(cc %in% names(beta)) beta[[cc]] else 0, numeric(1))
    eff <- as.vector(ci[["contrast"]] %*% b)
    mns <- vapply(seq_along(ci[["levels"]]), function(i) {
      cv <- stats::setNames(rep(0, length(main_cols) - length(prep[["num"]])), setdiff(main_cols, prep[["num"]]))
      cv[ci[["cols"]]] <- ci[["contrast"]][i, ]
      bt(unname(stats::predict(model, newdata = .doe_cat_nd(xc, cv, main_cols))))
    }, numeric(1))
    data.frame(Factor = ci[["letter"]], Name = ci[["name"]], Level = ci[["levels"]], Effect = eff, Adjusted_Mean = mns,
               In_Model = any(ci[["cols"]] %in% names(beta)), stringsAsFactors = FALSE)
  }))
  rownames(effects) <- NULL
  #Per-level stationary points
  bl <- msum[["cat_by_level"]]
  stat <- do.call(rbind, lapply(names(bl), function(k) {
    e <- bl[[k]]
    ca <- e[["canonical"]]
    if(is.null(ca)) return(data.frame(Levels = k, Nature = NA_character_, Predicted = NA_real_, stringsAsFactors = FALSE))
    ev <- ca[["eigen"]][["values"]]
    d <- data.frame(Levels = k, Nature = if(all(ev < 0)) "Maximum" else if(all(ev > 0)) "Minimum" else "Saddle point",
                    Predicted = unname(ca[["predicted"]])[1], stringsAsFactors = FALSE)
    for(f in names(ca[["xs"]])) d[[f]] <- ca[["xs"]][[f]]
    if(!is.null(ca[["xs_decoded"]])) for(f in names(ca[["xs_decoded"]])) d[[paste0(f, "_uncoded")]] <- unname(ca[["xs_decoded"]][[f]])
    d
  }))
  list(factors = names(cat_info), names = vapply(cat_info, function(ci) ci[["name"]], character(1)),
       levels = lapply(cat_info, function(ci) ci[["levels"]]), coding = coding, effects = effects,
       term_tests = .doe_cat_term_tests(model), stationary_by_level = stat, by_level = bl,
       optimum_by_level = msum[["tradopt"]][["by_level"]], numeric_factors = num_m, contrast_columns = setdiff(main_cols, prep[["num"]]))
}

#Internal: raw and coded model equations of a model with categorical contrast columns
.doe_cat_equations <- function(model, cat_info) {
  bb <- .doe_cat_beta(model)
  cn <- model[["codenames"]]
  beta <- bb[["beta"]]
  labs <- cn[match(names(beta), cn[, "data"]), "label"]
  ccols <- unlist(lapply(cat_info, function(ci) ci[["cols"]]), use.names = FALSE)
  tok <- function(ch) if(ch %in% LETTERS && !ch %in% ccols) paste0("x[", match(ch, LETTERS), "]") else paste0("c[", match(ch, ccols), "]")
  coded_terms <- vapply(names(beta), function(t) paste0(vapply(strsplit(t, "")[[1]], tok, character(1)), collapse = "*"), character(1))
  eqs <- c(raw = paste0(round(bb[["b0"]], 3), " + ", paste0(round(beta, 3), "*", labs, collapse = " + ")),
           coded = paste0(bb[["b0"]], " + ", paste0(beta, "*", coded_terms, collapse = " + ")))
  vapply(eqs, function(x) gsub("\\+[[:space:]]\\-", "- ", x), character(1))
}

#Internal: Term labels for Model_Results (categorical contrasts shown as D[level])
.doe_cat_term_labels <- function(terms, model) {
  cn <- model[["codenames"]]
  vapply(terms, function(t) {
    m <- match(t, cn[, "data"])
    if(is.na(m) || !grepl("[", cn[m, "label"], fixed = TRUE)) return(t)
    gsub("*", "", cn[m, "label"], fixed = TRUE)
  }, character(1), USE.NAMES = FALSE)
}

#Internal: round only the numeric columns of a data.frame (character columns such as categorical levels are kept)
.doe_round_df <- function(x, digits) {
  if(!is.data.frame(x)) return(round(x, digits))
  for(j in seq_along(x)) if(is.numeric(x[[j]])) x[[j]] <- round(x[[j]], digits)
  x
}

#Internal: resolve categorical level choices given in a 'hold'/'newdata'-like named list (by letter or uncoded name).
#Returns list(sel = named level index per categorical letter, rest = remaining (non-categorical) entries)
.doe_cat_split <- function(x, cat_info, default = 1L) {
  sel <- lapply(cat_info, function(ci) default)
  if(is.null(x) || length(x) == 0) return(list(sel = sel, rest = x, given = character(0)))
  if(!is.list(x)) x <- as.list(x)
  keep <- rep(TRUE, length(x))
  given <- character(0)
  for(i in seq_along(x)) {
    nm <- names(x)[i]
    if(is.null(nm)) next
    L <- if(nm %in% names(cat_info)) nm else {
      m <- which(vapply(cat_info, function(ci) identical(ci[["name"]], nm), logical(1)))
      if(length(m) == 0) m <- which(vapply(cat_info, function(ci) identical(sub("^[A-Z]_", "", ci[["name"]]), nm), logical(1)))
      if(length(m) == 1) names(cat_info)[m] else NA_character_
    }
    if(is.na(L)) next
    ci <- cat_info[[L]]
    v <- x[[i]]
    j <- if(is.character(v) || is.factor(v)) match(as.character(v), ci[["levels"]]) else {
      m <- match(round(as.numeric(v), 8), round(unname(ci[["coded_values"]]), 8))
      if(is.na(m) && as.numeric(v) %in% seq_along(ci[["levels"]])) as.integer(v) else m
    }
    if(length(j) != 1 || is.na(j)) stop("Unknown level '", v, "' for categorical factor '", ci[["name"]], "' (levels: ", paste0(ci[["levels"]], collapse = ", "), ")!")
    sel[[L]] <- j
    keep[i] <- FALSE
    given <- c(given, L)
  }
  list(sel = sel, rest = x[keep], given = given)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Fix the categorical factors of a doe_analyze() result at given levels
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Condition a DoE model with categorical factors on fixed factor levels
#'
#' @description Converts a \code{\link{doe_analyze}} result that contains categorical factors into an equivalent
#' numeric-only result in which every categorical factor is held at a chosen level. The categorical coefficients are
#' folded into the intercept and the linear terms of the numeric factors, so predictions are identical to those of the
#' original model at that level. The result can be passed to tools that only handle numeric factors (e.g.
#' \code{\link{doe_desir}}, \code{\link{doe_overlay}}), one level combination at a time.
#'
#' @param input The output of \code{\link{doe_analyze}} fitted with categorical factors.
#' @param levels A named \code{list} or \code{character} vector giving one level per categorical factor (names: coded
#' letters or uncoded factor names). Factors not listed are held at their first level.
#'
#' @details The conditioned models are \code{lm} objects refitted to the original model's predictions at the design
#' points (an exact fit), so their coefficients, equations and predictions are those of the original model at the chosen
#' levels; their standard errors and p-values are \strong{not} meaningful (use the original result for inference). The
#' \code{Orig_Data} keeps only the runs made at the chosen levels when there are enough of them, otherwise all runs.
#'
#' @return A \code{doe_analyze}-like \code{list} (\code{models}, \code{results}, \code{statements}, \code{call}) with
#' numeric factors only, plus \code{$levels}, the chosen level of each categorical factor.
#' @export
#'
#' @examples
#' d <- doe_ffd(levels = 2, factors = 3, fnames = c("P", "T", "Solvent"),
#'              flims = list(c(100, 300), c(35, 65), c(0, 1)), randomize = FALSE)$doe[[1]]
#' d$C_Solvent <- ifelse(d$C < 0, "Ethanol", "Water")
#' d <- rbind(d, d)
#' d$Run <- seq_len(nrow(d))
#' set.seed(1)
#' d$Yield <- 10 + 2 * d$A - d$B + 1.5 * (d$C_Solvent == "Water") + rnorm(nrow(d), sd = 0.1)
#' res <- doe_analyze(d, uc_facs = c("A_P", "B_T", "C_Solvent"), resp_var = "Yield", time_var = "Run",
#'                    mod_order = 1, verbose = FALSE)
#' fixed <- doe_cat_condition(res, levels = c(Solvent = "Water"))
#' fixed$results$final$Misc$Equation
#'
#' @seealso \code{\link{doe_analyze}}, \code{\link{predict_doe}}
doe_cat_condition <- function(input, levels = NULL) {
  if(!all(c("models", "results") %in% names(input))) stop("The 'input' must originate from the doe_analyze function!")
  cat_info <- input[["models"]][["initial"]][["cat_info"]]
  if(is.null(cat_info)) return(input)
  sp <- .doe_cat_split(as.list(levels), cat_info)
  if(length(sp[["rest"]]) > 0) stop("Unknown categorical factor(s) in 'levels': ", paste0(names(sp[["rest"]]), collapse = ", "))
  cv <- .doe_cat_cvals(cat_info, sp[["sel"]])
  lvnames <- vapply(names(cat_info), function(L) cat_info[[L]][["levels"]][sp[["sel"]][[L]]], character(1))
  out <- input
  for(m in names(input[["models"]])) {
    mod <- input[["models"]][[m]]
    prep <- mod[["cat_prep"]]
    num <- prep[["num"]]
    num_m <- num[num %in% mod[["codenames"]][, "data"]]
    fd <- .doe_cat_fold(mod, num_m, cv)
    md <- mod[["model"]]
    X <- md[, num_m, drop = FALSE]
    nd <- .doe_cat_nd(c(), cv, prep[["main_cols"]])
    yhat <- unname(stats::predict(mod, newdata = cbind.data.frame(X, nd[rep(1, nrow(X)), setdiff(colnames(nd), num_m), drop = FALSE])))
    effs <- mod[["codenames"]]
    effs <- effs[vapply(effs[, "data"], function(t) all(strsplit(t, "")[[1]] %in% num_m), logical(1)), c("data", "formula", "label"), drop = FALSE]
    rv <- input[["results"]][[m]][["Misc"]][["Response"]]
    dfit <- X
    for(t in effs[nchar(effs[, "data"]) == 2, "data"]) { ch <- strsplit(t, "")[[1]]; dfit[[t]] <- dfit[[ch[1]]] * dfit[[ch[2]]] }
    dfit[[rv]] <- yhat
    fml <- stats::as.formula(paste0(rv, " ~ ", if(nrow(effs) > 0) paste0(effs[, "formula"], collapse = " + ") else "1"))
    nm <- stats::lm(fml, data = dfit)
    nm[["codenames"]] <- effs
    if(!is.null(mod[["realnames"]])) nm[["realnames"]] <- mod[["realnames"]][match(num_m, mod[["codenames"]][nchar(mod[["codenames"]][, "data"]) == 1, "data"])]
    od <- mod[["orig_df"]]
    if(is.data.frame(od)) {
      keep <- rep(TRUE, nrow(od))
      for(L in names(cat_info)) keep <- keep & cat_info[[L]][["index"]] == sp[["sel"]][[L]]
      if(sum(keep) > length(num_m) + 1) od <- od[keep, , drop = FALSE]
      drop_cols <- c(names(cat_info), stats::na.omit(vapply(cat_info, function(ci) ci[["uncoded"]], character(1))))
      od <- od[, !colnames(od) %in% drop_cols, drop = FALSE]
      nm[["orig_df"]] <- od
    }
    if(!is.null(mod[["boxcox_lambda"]])) nm[["boxcox_lambda"]] <- mod[["boxcox_lambda"]]
    out[["models"]][[m]] <- nm
    eqs <- c(raw = paste0(round(fd[["b0"]], 3), if(nrow(effs) > 0) paste0(" + ", paste0(round(stats::coef(nm)[-1], 3), "*", effs[, "label"], collapse = " + ")) else ""),
             coded = paste0(fd[["b0"]], if(nrow(effs) > 0) paste0(" + ", paste0(stats::coef(nm)[-1], "*", effs[, "label"], collapse = " + ")) else ""))
    for(i in seq_along(LETTERS)) eqs["coded"] <- gsub(LETTERS[i], paste0("x[", i, "]"), eqs["coded"], fixed = TRUE)
    eqs <- vapply(eqs, function(x) gsub("\\+[[:space:]]\\-", "- ", x), character(1))
    if("coded_bt" %in% names(input[["results"]][[m]][["Misc"]][["Equation"]])) eqs["coded_bt"] <- .doe_bc_inv_expr(eqs[["coded"]], mod[["boxcox_lambda"]])
    out[["results"]][[m]][["Misc"]][["Equation"]] <- eqs
    if(!is.null(nm[["realnames"]])) out[["results"]][[m]][["Misc"]][["Factor_Names"]] <- nm[["realnames"]]
    if(is.data.frame(od)) out[["results"]][[m]][["Orig_Data"]] <- od
    bl <- input[["results"]][[m]][["Model_Metrics"]][["Categorical"]][["by_level"]]
    hit <- Filter(function(e) all(e[["levels"]] == lvnames[names(e[["levels"]])]), bl)
    ca <- if(length(hit) > 0) hit[[1]][["canonical"]] else NULL
    if(!is.null(ca)) out[["results"]][[m]][["Model_Metrics"]][["Canonical_Analysis"]] <- ca
    out[["results"]][[m]][["Model_Metrics"]][["Categorical_Levels"]] <- lvnames
  }
  out[["levels"]] <- lvnames
  out
}

#Internal: predict_doe() for one model with categorical factors
.doe_cat_predict <- function(curmod, cures, newdata, coded, iv_types, get_ivs) {
  cat_info <- curmod[["cat_info"]]
  prep <- curmod[["cat_prep"]]
  cn <- curmod[["codenames"]]
  cn_main <- cn[nchar(cn[, "data"]) == 1, "data"]
  num_m <- prep[["num"]][prep[["num"]] %in% cn[, "data"]]
  rn <- curmod[["realnames"]]
  uc_map <- if(!is.null(rn) && length(rn) == length(cn_main)) stats::setNames(rn, cn_main) else NULL
  num_uc <- if(!is.null(uc_map)) unname(uc_map[num_m]) else NULL
  orig <- curmod[["orig_df"]]
  respname <- cures[["Misc"]][["Response"]]
  newdata <- as.data.frame(newdata, stringsAsFactors = FALSE)
  nms <- colnames(newdata)
  if(is.null(nms)) stop("The 'newdata' must be named for models with categorical factors!")
  cat_m <- names(cat_info)[vapply(cat_info, function(ci) any(vapply(cn[, "data"], function(t) any(strsplit(t, "")[[1]] %in% ci[["cols"]]), logical(1))), logical(1))]
  #Categorical levels per row
  nr <- nrow(newdata)
  sel_rows <- lapply(seq_len(nr), function(r) .doe_cat_split(as.list(newdata[r, , drop = FALSE]), cat_info))
  given <- unique(unlist(lapply(sel_rows, function(x) x[["given"]])))
  if(!all(cat_m %in% given)) stop("The 'newdata' must give a level for every categorical factor in the model: ",
                                  paste0(vapply(cat_info[cat_m], function(ci) ci[["name"]], character(1)), collapse = ", "), "!")
  rest_names <- names(sel_rows[[1]][["rest"]])
  if(is.null(rest_names)) rest_names <- character(0)
  #Numeric factors: coded letters or uncoded names (not mixed)
  if(length(num_m) > 0) {
    if(all(num_m %in% rest_names)) {
      nnames <- num_m
    } else if(!is.null(num_uc) && all(num_uc %in% rest_names)) {
      nnames <- num_uc
    } else stop("The 'newdata' must contain all numeric model factors: ", paste0(if(!is.null(num_uc)) num_uc else num_m, collapse = ", "), "!")
    vals <- as.data.frame(lapply(nnames, function(nm) suppressWarnings(as.numeric(newdata[[nm]]))))
    colnames(vals) <- nnames
    if(anyNA(vals)) stop("Numeric factor values in 'newdata' must be numbers!")
  } else vals <- as.data.frame(matrix(nrow = nr, ncol = 0))
  can_decode <- !is.null(num_uc) && length(num_m) > 0 && is.data.frame(orig) && all(num_uc %in% colnames(orig))
  if(coded) {
    cvals <- stats::setNames(vals, num_m)
    ucvals <- if(can_decode) stats::setNames(as.data.frame(doe_decode(cvals, orig, num_m, num_uc, task = "decode")[["newvals"]]), num_uc) else NULL
  } else {
    if(!can_decode && length(num_m) > 0) stop("Uncoded predictions require all uncoded factor associations to be specified!")
    ucvals <- stats::setNames(vals, num_uc)
    cvals <- if(length(num_m) > 0) stats::setNames(as.data.frame(doe_decode(ucvals, orig, num_m, num_uc, task = "code")[["newvals"]]), num_m) else vals
  }
  mscale <- if(identical(prep[["which_facs"]], "uncoded") && !is.null(ucvals)) stats::setNames(ucvals, num_m) else cvals
  cvmat <- do.call(rbind, lapply(sel_rows, function(x) .doe_cat_cvals(cat_info, x[["sel"]])))
  if(is.null(dim(cvmat))) cvmat <- matrix(cvmat, nrow = nr)
  mdata <- cbind.data.frame(mscale, as.data.frame(cvmat, check.names = FALSE))
  for(m in setdiff(prep[["main_cols"]], colnames(mdata))) mdata[[m]] <- 0
  tr_pred <- stats::predict(curmod, newdata = mdata)
  pred <- .doe_bt_model(curmod, tr_pred)
  lvl <- lapply(names(cat_info), function(L) vapply(sel_rows, function(x) cat_info[[L]][["levels"]][x[["sel"]][[L]]], character(1)))
  names(lvl) <- names(cat_info)
  out <- cvals
  for(L in cat_m) out[[L]] <- lvl[[L]]
  if(!is.null(ucvals)) {
    out <- cbind.data.frame(out, ucvals)
    for(L in cat_m) out[[cat_info[[L]][["name"]]]] <- lvl[[L]]
  }
  out[[respname]] <- unname(pred)
  ivs <- NULL
  if(length(iv_types) > 0) {
    ivs <- as.data.frame(lapply(get_ivs(curmod, mdata), function(v) .doe_bt_model(curmod, v)))
    out <- cbind.data.frame(out, ivs)
  }
  if(!is.null(curmod[["boxcox_lambda"]])) out[[paste0(respname, "_transformed")]] <- unname(tr_pred)
  rownames(out) <- NULL
  list(df = out, pred = pred, ivs = ivs)
}
