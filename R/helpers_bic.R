#' @title Show kinetic model parameters and their description
#'
#' @description Displays names, units, and descriptions of kinetic model and Cost of Manufacturing
#' calculation parameters implemented in \pkg{supeRcrit}.
#'
#' @param type The type of model to show parameters for. One or more of: \code{"bic"} (BIC model),
#' \code{"ts"} (two-site kinetic desorption model),
#' and/or \code{"com"} (Cost of Manufacturing).
#'
#' @return A \code{data.frame} with types, names, units, and descriptions of model parameters.
#'
#' @details
#' Units of the BIC mass-transfer parameters follow Sovova (2005, Tables 3-5 and p. 48): the coefficients
#' \eqn{k_f} and \eqn{k_s} are in m/s, the specific areas \eqn{a_0} and \eqn{a_s} in 1/m, and the products
#' \eqn{k_fa_0}, \eqn{k_sa_s} and \eqn{k_sa_0} in 1/s. (The nomenclature on p. 36 of Sovova 2005, copied by
#' Rizza 2014, lists \eqn{k_f} and \eqn{k_s} in 1/s, which is inconsistent with the paper's own tables.)
#' \code{"ksas"} is \eqn{k_sa_s} of the simplified model (Sovova 2005, Eq. 57); \code{"ksa0"} is \eqn{k_sa_0} of the
#' complete model (Sovova 1994, written as Sovova 2005, Eq. 58) and \code{"ksas_equiv"} = \eqn{k_sa_0(1-r)} is its
#' equivalent \eqn{k_sa_s} (Sovova 2005, p. 47). The insoluble mass \eqn{N_m} in \code{\link{bicmod}} output is in kg.
#'
#' @references
#' Sovova, H. (1994), 'Rate of the vegetable oil extraction with supercritical CO2 - I. Modelling of extraction curves',
#' \emph{Chemical Engineering Science} \strong{49} (3), pp. 409-414, DOI: \url{https://doi.org/10.1016/0009-2509(94)87012-8}.
#'
#' Sovova, H. (2005), 'Mathematical model for supercritical fluid extraction of natural products and extraction curve evaluation', \emph{The Journal of Supercritical Fluids} \strong{33} (1), pp. 35-52, DOI: \url{https://doi.org/10.1016/j.supflu.2004.03.005}.
#'
#' @export
#'
#' @examples
#' #Show parameter list for the Broken and Intact Cells (BIC) model
#' show_pars("bic")
show_pars <- function(type) {
  if(!any(c("bic", "ts", "com") %in% type)) stop("Unrecognised 'type' argument! Must be one of: 'bic', 'ts', and/or 'com'!")
  if(length(type)!=1|!is.character(type)) stop("The 'type' of parameters to display must be a single character string!")
nmvec <- c(bic = "BIC", ts = "twosite", com = "COM")
if(!any(type %in% names(nmvec))) stop(paste0("The type of model to show parameters for is incorrect! Possible values are: ", paste0(names(nmvec), collapse = ", "),"!"))
else {
  out <- desc_pars[[nmvec[type]]]
  if (identical(type, "bic")) out <- .bic_desc_fix(out)
  return(out)
}
}

# Units/descriptions of the BIC parameter table (desc_pars$BIC in R/sysdata.rda), corrected after Sovova (2005,
# Tables 3-5, p. 48; Eq. 57) and the complete-model parameter naming (ksa0, ksas_equiv). Idempotent: rows are set by
# (type, parameter), missing rows are inserted after an anchor row, so a regenerated desc_pars is left unchanged.
.bic_desc_fix <- function(d) {
  cols <- c("type", "parameter", "units", "description")
  if (!is.data.frame(d) || !all(cols %in% names(d))) return(d)
  for (k in cols) if (is.factor(d[[k]])) d[[k]] <- as.character(d[[k]])
  fix <- list(
    list("input", "Nm", "kg", "Mass of insoluble material (kg)", NULL),
    list("adjustable", "kf", "m/s", "Fluid phase mass transfer coefficient (m/s)", NULL),
    list("adjustable", "kfa0", "1/s", "Product of kf and a0 (1/s)", NULL),
    list("adjustable", "ks", "m/s", "Solid phase mass transfer coefficient (m/s)", NULL),
    list("adjustable", "ksas", "1/s", "Product of ks and as (1/s; simplified model, Sovova 2005 Eq. 57)", NULL),
    list("adjustable", "ksa0", "1/s", "Product of ks and a0 (1/s; complete model = Sovova 1994, Sovova 2005 Eq. 58)", "ksas"),
    list("adjustable", "ksas_equiv", "1/s", "ksa0 x (1 - r): complete-model equivalent of ks*as (1/s)", "ksa0"))
  for (f in fix) {
    i <- which(d$type == f[[1]] & d$parameter == f[[2]])
    if (length(i)) {
      d$units[i] <- f[[3]]; d$description[i] <- f[[4]]
    } else if (!is.null(f[[5]])) {
      row <- d[1, , drop = FALSE]
      row[1, ] <- NA
      row$type <- f[[1]]; row$parameter <- f[[2]]; row$units <- f[[3]]; row$description <- f[[4]]
      a <- which(d$type == f[[1]] & d$parameter == f[[5]])
      pos <- if (length(a)) a[1] else nrow(d)
      d <- rbind(d[seq_len(pos), , drop = FALSE], row, d[-seq_len(pos), , drop = FALSE])
    }
  }
  rownames(d) <- NULL
  d
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Load internal data (mainly useful for function examples)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' Load internal package data where necessary
#'
#' @param dtname Name of dataset. One of \code{c("doe_base", "doe_lst1", "doe_lst2", "gcm_cnt", "gcm_int",
#' "gcm_smarts", "solv_dmass", "solv_dmol", "solv_mv")}
#'
#' @return The selected internal data.
#' @export
#'
#' @examples
#' \dontrun{
#' load_internal("doe_lst1")
#' }
load_internal <- function(dtname) {
  int_nms <- c("doe_base", "doe_lst1", "doe_lst2", "gcm_cnt", "gcm_int",
               "gcm_smarts", "solv_dmass", "solv_dmol", "solv_mv", "solv_iscrit")
  if(!all(dtname %in% int_nms)) stop(paste0("Internal dataset name must be one of: ", paste0(int_nms, collapse = ", "), "!"))
  else return(eval(parse(text = dtname)))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Run segmented regression to calculate the breakpoint where CER (Constant Extraction Rate) ends
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Run segmented regression to estimate CER endpoint
#'
#' @description Estimates the number of observation along an extraction curve
#' using \code{\link[segmented]{segreg}} or \code{\link[segmented]{stepreg}}.
#' May be used in preparation for the \code{\link{bicmod}}.
#'
#' @param input A \code{data.frame} containing the time \code{x} and \code{y} values of the extraction curve.
#' @param x,y Both are \code{character} column names identifying x- and y-values in the \code{input} data.
#' @param plt A \code{logical} switch specifying whether to plot segmented regression results (defaults to \code{TRUE}).
#' @param segmode Segmentation mode to use. One of: \code{"step"} (default) or \code{"seg"}.
#'
#' @return A single \code{numeric} value showing the observation number at which the CER likely ends.
#' @export
#'
#' @examples
#' oec_bp(input = sfex[[1]][["data"]], x = "time_min", y = "yield_g")
#'
#' @seealso \code{\link{bicmod}}
#'
#' @importFrom stats as.formula
#' @importFrom graphics points
#' @importFrom segmented seg stepreg
#'
oec_bp <- function(input, x, y, plt = TRUE, segmode = "step") {
  if(!any(c("step","seg") %in% segmode)) stop("Argument 'segmode' must be one of: 'seg' or 'step'!")

  #Make formula
  segform <- as.formula(paste0(y, " ~ seg(", x, ")", collapse = ""))

  #Segmented
  if(segmode=="seg") {
    seg <- segmented::segreg(segform, data = input, npsi = 1) #Estimate a singular breakpoint
    n_time <- seg[["psi"]][1,"Est."]
  } else {
    seg <- segmented::stepreg(segform, data = input, npsi = 1) #In stepmented mode
    n_time <- seg[["psi.rounded"]][1]
  }
  n_time <- which.min(abs(input[,x]-n_time)) #Get closest time point from result

  if(plt) {
    plot(seg)
    if(segmode=="seg") points(seg)
  }
  return(n_time)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Calculate CO2 and CO2+EtOH density using Bender Equation
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Calculate CO2 density using Bender EoS
#'
#' @description Uses the Bender Equation of State to calculate CO2 density (g/L or g/mL) and specific enthalpy (kJ/kg)
#' between 1-1000 bar and -50 to 300 degress Celsius.
#' Part of the \code{bicmod} workflow.
#'
#' @param pres,temp Pressure (in bar) and temperature (in degrees Celsius) for which to return the CO2 density.
#' @param units Units required for output density as a \code{character} value. One of: \code{"g/L"} or \code{"g/mL"}.
#'
#' @return A named \code{numeric} vector containing the density (\code{["rho"]}) in chosen \code{units} and the specific enthalpy (\code{"ent"}).
#' @export
#'
#' @examples
#' bendens(300, 45)
#' bendens(800, 70, "g/mL")
#'
#' @details
#' For the complete Bender Equation of State used to calculate density and enthalpy herein, see \strong{Eqs. 1.1-1.4} in Rizza (2014).
#'
#' @references
#' Bender, E. (1975), 'Equations of state for ethylene and propylene', \emph{Cryogenics} \strong{15} (11), pp. 667-673, DOI: \url{https://doi.org/10.1016/0011-2275(75)90100-9}.
#'
#' Ghazouani, J., Chouaieb, O., Bellagi, A. (2005), 'Evaluation of the parameters of the Bender equation of state for low acentric factor fluids and carbon dioxide', \emph{Thermochimica Acta} \strong{432} (1), pp. 10-19, DOI: \url{https://doi.org/10.1016/j.tca.2004.11.008}.
#'
#' Rizza, C.S. (2014), \emph{Experiments and Modeling of Supercritical CO2 Extraction of Lipids from Microalgae}, MSc thesis, Universita Degli Studi Di Padova, Dipartimento Di Ingegneria Industriale.
#'
#' Sievers, U. (1984), 'Die thermodynamischen Eigenschaften von Kohlendioxid', \emph{Forsch Ing-Wes} \strong{50}, p. 192, DOI: \url{https://doi.org/10.1007/BF02560841}.
#'
#' @seealso \code{\link{bicmod}}
#'
#' @importFrom stats setNames
bendens <- function(pres, temp, units = "g/L") {
  #Preliminary checks
  if(!all(is.numeric(c(pres,temp)))|length(c(pres,temp))!=2) stop("Input data 'pres' and 'temp' must both be numeric values!")
  if(pres<1|pres>1000) stop("Pressure must be between 1 and 1000 bar!")
  if(-50>=temp|temp>300) stop("Temperature must be between -50 and 300 degress Celsius!")
  if(!any(c("g/L","g/mL") %in% units)) stop("Arguments 'units' must be one of 'g/L' or 'g/mL'!")

  #Convert pressure and temperature to MPa and Kelvin, respectively
  pres <- pres/10
  temp <- temp + 273.15

  #Define Bender equation coefficients
  #For density (Eq. 1.1 in Rizza, 2014)
  R <- 0.188918
  a <- c(0.22488558, 0.13717965e3, 0.14430214e5, 0.29630491e7, 0.20606039e9, 0.45554393e-1, 0.77042840e2, 0.40602371e5, 0.40029509, -0.39436077e3,
         0.12115286, 0.10783386e3, 0.43962336e2, -0.36505545e8, 0.19490511e11, -0.29186718e13, 0.24358627e8, -0.37546530e11, 0.11898141e14, 0.50000000e1)
  abs <- c(Bn = a[1]*temp - a[2] - a[3]/temp - a[4]/temp^2 - a[5]/temp^3,
           Cn = a[6]*temp + a[7] + a[8]/temp,
           Dn = a[9]*temp + a[10],
           En = a[11]*temp + a[12],
           Fn = a[13],
           Gn = a[14]/temp^2 + a[15]/temp^3 + a[16]/temp^4,
           Hn = a[17]/temp^2 + a[18]/temp^3 + a[19]/temp^4)

  #Additional coefficients for enthalpy (Eq. 1.4 in Rizza, 2014)
  h0 <- 0
  t0 <- 298.15
  tb <- 1000
  es <- c(0.1853128e-3, -0.8552719e-2, 0.1450667, -1.068975, 5.219996, 1.833078, -0.5882021)
  der <- c(Bn = a[1]*temp + a[3]/temp + 2*a[4]/temp^2 + 3*a[5]/temp^3,
           Cn = a[6]*temp - a[8]/temp,
           Dn = a[9]*temp,
           En = a[11]*temp,
           Fn = 0,
           Gn = -2*a[14]/temp^2 - 3*a[15]/temp^3 - 4*a[16]/temp^4,
           Hn = -2*a[17]/temp^2 - 3*a[18]/temp^3 - 4*a[19]/temp^4)

  #Calculate density. Bracket the specific density (kg/L) in [0, 1.5]: supercritical CO2 exceeds 1 kg/L at
  #high pressure (~1.1-1.2 kg/L near 1000 bar / low T), so the old [0,1] upper bound left the root un-bracketed
  #there and the bisection railed to 1 -> a spurious 1000 g/L clamp (NIST ~1097). 1.5 covers the whole valid
  #input range (pres <= 1000 bar) while still bracketing the single supercritical root.
  ac <- c(0, 1.5)
  e <- 0.000001
  rhox <- function(x) {
    R*temp*x + abs["Bn"]*x^2 + abs["Cn"]*x^3 + abs["Dn"]*x^4 + abs["En"]*x^5 + abs["Fn"]*x^6 + (abs["Gn"]+abs["Hn"]*x^2)*x^3*exp(-a[20]*x^2) - pres
  }
  fs <- sapply(ac, rhox)

  while(abs(ac[2]-ac[1]) > e) {
    rho <- mean(ac, na.rm = TRUE)
    fb <- rhox(rho)
    if(fs[1]*fb <= 0) {
      ac[2] <- rho
      fs[2] <- fb
    } else {
      ac[1] <- rho
      fs[1] <- fb
    }
  }

  #Calculate enthalpy from density and temperature
  h <- h0 + R*tb*(-es[1]/3 * ((temp/tb)^(-3) - (t0/tb)^(-3)) -
                    es[2]/2 * ((temp/tb)^(-2) - (t0/tb)^(-2)) -
                    es[3] * ((temp/tb)^(-1) - (t0/tb)^(-1)) +
                    es[4] * log(temp/t0) + es[5] * ((temp/tb)-(t0/tb)) +
                    es[6]/2 * ((temp/tb)^2 - (t0/tb)^2) +
                    es[7]/3 * ((temp/tb)^3 - (t0/tb)^3)) +
    (2*abs["Bn"] - der["Bn"])*rho + 1/2*(3*abs["Cn"]-der["Cn"])*rho^2 +
    1/3*(4*abs["Dn"]-der["Dn"])*rho^3 + 1/4*(5*abs["En"]-der["En"])*rho^4 +
    1/5*(6*abs["Fn"]-der["Fn"])*rho^5 + (abs["Gn"]+abs["Hn"]*rho^2) * rho^2 * exp(-a[20]*rho^2) +
    (abs["Gn"]-der["Gn"]) * 1/(2*a[20]) * (1-exp(-a[20]*rho^2)) +
    (abs["Hn"]-der["Hn"]) * 1/(2*a[20]^2) * (1-(a[20]*rho^2+1) * exp(-a[20]*rho^2)) +
    R*(temp-t0)

  if(units=="g/L") rho <- rho*1000
  finres <- unname(c(rho,h))

  return(setNames(finres, c("rho","ent")))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION A1: Calculate CO2 density via the Span-Wagner reference EoS
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Calculate CO2 density and enthalpy using the Span-Wagner (1996) reference EoS
#'
#' @description
#' Computes CO2 density (g/L or g/mL) and specific enthalpy (kJ/kg) from pressure
#' and temperature using the Span & Wagner (1996) reference equation of state, the
#' IUPAC/NIST standard for CO2. Density is obtained by solving
#' \eqn{P = \rho R T (1 + \delta\, \phi^r_\delta)} for density via bisection;
#' enthalpy follows from
#' \eqn{h = R T (1 + \tau(\phi^0_\tau + \phi^r_\tau) + \delta\,\phi^r_\delta)},
#' with \eqn{\delta = \rho/\rho_c} and \eqn{\tau = T_c/T}.
#'
#' A higher-accuracy alternative to \code{\link{bendens}} in the near-critical /
#' pseudo-critical region. Enthalpy uses the SAME reference as \code{bendens}
#' (zero for the ideal gas at 298.15 K), so the two functions are interchangeable.
#' Use \code{\link{co2dens}} to select the EoS at run time.
#'
#' Scope: the single-phase supercritical region (temperature above the critical
#' point, ~31 degrees Celsius). Subcritical two-phase branch selection is not
#' implemented; subcritical inputs raise an error (handled gracefully by
#' \code{\link{co2dens}}).
#'
#' @param pres,temp Pressure (in bar) and temperature (in degrees Celsius).
#' @param units Units for output density. One of: \code{"g/L"} (= kg/m3) or \code{"g/mL"}.
#'
#' @return A named \code{numeric} vector with the density (\code{["rho"]}) in the
#' chosen \code{units} and the specific enthalpy (\code{["ent"]}, kJ/kg).
#' @export
#'
#' @examples
#' swdens(100, 40)
#' swdens(300, 45, "g/mL")
#'
#' @references
#' Span, R. & Wagner, W. (1996), 'A New Equation of State for Carbon Dioxide Covering
#' the Fluid Region from the Triple-Point Temperature to 1100 K at Pressures up to
#' 800 MPa', \emph{J. Phys. Chem. Ref. Data} \strong{25} (6), pp. 1509-1596,
#' DOI: \url{https://doi.org/10.1063/1.555991}.
#'
#' @seealso \code{\link{bendens}}, \code{\link{co2dens}}
#'
#' @importFrom stats setNames
swdens <- function(pres, temp, units = "g/L") {
  if (!all(is.numeric(c(pres, temp))) || length(c(pres, temp)) != 2)
    stop("Input data 'pres' and 'temp' must both be numeric values!")
  if (pres < 1 || pres > 8000) stop("Pressure must be between 1 and 8000 bar!")
  if (!any(c("g/L", "g/mL") %in% units))
    stop("Argument 'units' must be one of 'g/L' or 'g/mL'!")
  # Supercritical-only scope: below Tc the isotherm is non-monotonic (two-phase
  # loop) and the single-branch solver is not valid. Reject explicitly so that
  # co2dens() can fall back to Bender rather than returning a wrong-branch root.
  if (temp + 273.15 <= 304.1282)
    stop("swdens() supports the supercritical region only (temperature must exceed the critical point, ~31 C).")

  ## --- CO2 reference constants (Span & Wagner 1996) ---
  Tc   <- 304.1282      # K
  rhoc <- 467.6         # kg/m3
  R_J  <- 8.31451 / 0.0440098   # J/(kg*K) specific gas constant
  R_kJ <- R_J / 1000            # kJ/(kg*K) for enthalpy
  T0   <- 298.15        # K, enthalpy datum (ideal gas h = 0), matches bendens

  ## --- Residual Helmholtz coefficients (Span-Wagner Table 31) ---
  np <- c(0.38856823203161, 2.9385475942740, -5.5867188534934, -0.76753199592477,
          0.31729005580416, 0.54803315897767, 0.12279411220335)
  dp <- c(1,1,1,1,2,2,3); tp <- c(0,0.75,1,2,0.75,2,0.75)
  ne <- c(2.1658961543220, 1.5841735109724, -0.23132705405503, 0.058116916431436,
          -0.55369137205382, 0.48946615909422, -0.024275739843501, 0.062494790501678,
          -0.12175860225246, -0.37055685270086, -0.016775879700426, -0.11960736637987,
          -0.045619362388896, 0.035612789270346, -0.0074427727132052, -0.0017395704902432,
          -0.021810121289527, 0.024332166559236, -0.037440133423463, 0.14338715756878,
          -0.13491969083286, -0.023151225053480, 0.012363125492901, 0.0021058321972940,
          -0.00033958519026368, 0.0055993651771592, -0.00030335118055646)
  de <- c(1,2,4,5,5,5,6,6,6, 1,1,4,4,4,7,8, 2,3,3, 5,5,6,7,8,10, 4, 8)
  te <- c(1.5,1.5,2.5,0,1.5,2,0,1,2, 3,6,3,6,8,6,0, 7,12,16, 22,24,16,24,8,2, 28, 14)
  ce <- c(rep(1,9), rep(2,7), rep(3,3), rep(4,6), 5, 6)
  ng <- c(-213.65488688320, 26641.569149272, -24027.212204557, -283.41603423999, 212.47284400179)
  dg <- c(2,2,2,3,3); tg <- c(1,0,1,3,3)
  alp <- c(25,25,25,15,20); bet <- c(325,300,300,275,275)
  gam <- c(1.16,1.19,1.19,1.25,1.22); eps <- c(1,1,1,1,1)
  na_n <- c(-0.66642276540751, 0.72608632349897, 0.055068668612842)
  na_a <- c(3.5,3.5,3.0); na_b <- c(0.875,0.925,0.875); na_beta <- c(0.3,0.3,0.3)
  na_A <- c(0.7,0.7,0.7); na_B <- c(0.3,0.3,1.0); na_C <- c(10,10,12.5); na_D <- c(275,275,275)

  ## --- Ideal-gas Helmholtz coefficients (Span-Wagner Table 27) ---
  # Only the tau-dependent parts matter for enthalpy (constants cancel in the datum).
  a0_log <- 2.5
  a0_2   <- -3.70454304 + 8.82013935801453   # lead a2 + CoolProp enthalpy-offset a2
  n0 <- c(1.99427042, 0.62105248, 0.41195293, 1.04028922, 0.08327678)
  th0 <- c(3.15163, 6.1119, 6.77708, 11.32384, 27.08792)

  ## delta-derivative of residual Helmholtz energy
  phir_d <- function(delta, tau) {
    s <- sum(np * dp * delta^(dp - 1) * tau^tp)
    ed <- delta^ce
    s <- s + sum(ne * exp(-ed) * delta^(de - 1) * tau^te * (de - ce * ed))
    gau <- exp(-alp * (delta - eps)^2 - bet * (tau - gam)^2)
    s <- s + sum(ng * gau * delta^(dg - 1) * tau^tg * (dg - 2 * alp * delta * (delta - eps)))
    for (i in 1:3) {
      dm1 <- delta - 1; d2 <- dm1 * dm1
      psi   <- exp(-na_C[i] * d2 - na_D[i] * (tau - 1)^2)
      theta <- (1 - tau) + na_A[i] * d2^(1 / (2 * na_beta[i]))
      Delta <- theta^2 + na_B[i] * d2^na_a[i]
      dpsi  <- -2 * na_C[i] * dm1 * psi
      dDelta <- if (abs(dm1) < 1e-12) 0 else
        dm1 * (na_A[i] * theta * (2 / na_beta[i]) * d2^(1/(2*na_beta[i]) - 1) +
                 2 * na_B[i] * na_a[i] * d2^(na_a[i] - 1))
      Db   <- Delta^na_b[i]
      Dbm1 <- if (Delta == 0) 0 else Delta^(na_b[i] - 1)
      s <- s + na_n[i] * (Db * (psi + delta * dpsi) + na_b[i] * Dbm1 * dDelta * delta * psi)
    }
    s
  }

  ## tau-derivative of residual Helmholtz energy
  phir_t <- function(delta, tau) {
    s <- sum(np * delta^dp * tp * tau^(tp - 1))
    s <- s + sum(ne * delta^de * te * tau^(te - 1) * exp(-delta^ce))
    gau <- exp(-alp * (delta - eps)^2 - bet * (tau - gam)^2)
    s <- s + sum(ng * delta^dg * tau^(tg - 1) * gau * (tg - 2 * bet * tau * (tau - gam)))
    for (i in 1:3) {
      dm1 <- delta - 1; d2 <- dm1 * dm1
      psi   <- exp(-na_C[i] * d2 - na_D[i] * (tau - 1)^2)
      theta <- (1 - tau) + na_A[i] * d2^(1 / (2 * na_beta[i]))
      Delta <- theta^2 + na_B[i] * d2^na_a[i]
      Db   <- Delta^na_b[i]
      Dbm1 <- if (Delta == 0) 0 else Delta^(na_b[i] - 1)
      s <- s + na_n[i] * delta * psi * (-2 * na_b[i] * theta * Dbm1 - 2 * na_D[i] * (tau - 1) * Db)
    }
    s
  }

  ## tau-derivative of ideal-gas Helmholtz energy
  phi0_t <- function(tau) a0_2 + a0_log / tau + sum(n0 * th0 / (exp(th0 * tau) - 1))

  Tk <- temp + 273.15
  Ptgt <- pres * 1e5                       # Pa
  tau <- Tc / Tk
  Pfun <- function(rho) rho * R_J * Tk * (1 + (rho / rhoc) * phir_d(rho / rhoc, tau)) - Ptgt

  ## bisection on the monotonic single-phase supercritical branch
  lo <- 1e-3; hi <- 1600
  flo <- Pfun(lo); fhi <- Pfun(hi)
  if (flo * fhi > 0) stop("Density root not bracketed (point may be subcritical/two-phase; swdens supports T > Tc).")
  for (k in 1:200) {
    mid <- 0.5 * (lo + hi); fm <- Pfun(mid)
    if (flo * fm <= 0) { hi <- mid; fhi <- fm } else { lo <- mid; flo <- fm }
    if (hi - lo < 1e-9 * mid) break
  }
  rho <- 0.5 * (lo + hi)                    # kg/m3 == g/L
  delta <- rho / rhoc

  ## specific enthalpy, rebased to ideal gas = 0 at T0 (= bendens datum)
  h_real  <- R_kJ * Tk * (1 + tau * (phi0_t(tau) + phir_t(delta, tau)) + delta * phir_d(delta, tau))
  tau0    <- Tc / T0
  h_ideal <- R_kJ * T0 * (1 + tau0 * phi0_t(tau0))
  ent <- h_real - h_ideal

  if (units == "g/mL") rho <- rho / 1000
  setNames(c(rho, ent), c("rho", "ent"))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION A2: Dispatch CO2 density to a selectable equation of state
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Calculate CO2 density and enthalpy with a selectable equation of state
#'
#' @description Convenience dispatcher returning CO2 density (g/L or g/mL) and
#' specific enthalpy (kJ/kg) from either the \strong{Bender} EoS
#' (\code{\link{bendens}}, the default) or the \strong{Span-Wagner (1996)}
#' reference EoS (\code{\link{swdens}}). Both back-ends share an identical
#' signature and return value, so \code{co2dens} is a drop-in replacement for
#' \code{bendens}. If Span-Wagner is requested outside its supported
#' single-phase supercritical range (temperature at or below the critical point,
#' ~31 degrees Celsius), \code{co2dens} falls back to Bender and emits a
#' \code{\link{warning}}, so it is always safe to call.
#'
#' @param pres,temp Pressure (in bar) and temperature (in degrees Celsius).
#' @param units Units for output density. One of: \code{"g/L"} or \code{"g/mL"}.
#' @param eos Equation of state to use. One of: \code{"bender"} (default) or
#' \code{"spanwagner"}.
#'
#' @return A named \code{numeric} vector containing the density (\code{["rho"]})
#' in the chosen \code{units} and the specific enthalpy (\code{["ent"]}, kJ/kg).
#' @export
#'
#' @examples
#' co2dens(300, 45)                      # Bender (default)
#' co2dens(300, 45, eos = "spanwagner")  # Span-Wagner reference EoS
#'
#' @seealso \code{\link{bendens}}, \code{\link{swdens}}
co2dens <- function(pres, temp, units = "g/L", eos = c("bender", "spanwagner")) {
  eos <- match.arg(eos)
  if (eos == "spanwagner") {
    res <- tryCatch(swdens(pres, temp, units), error = function(e) NULL)
    if (!is.null(res)) return(res)
    warning(sprintf(paste("Span-Wagner EoS unavailable at %g bar / %g C",
                          "(outside the supercritical range); using Bender instead."),
                    pres, temp), call. = FALSE)
  }
  bendens(pres, temp, units)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION B: Calculate EtOH density or that + CO2
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Calculate density of ethanol and its mixtures with CO2
#'
#' @description Calculates the density of pure ethanol at specific temperatures.
#' The density of CO2-ethanol mixtures may also be calculated via the Linear Blend Rule, but density of CO2 must be provided
#' (for example, from the \code{\link{bendens}} function).
#' Part of the \code{bicmod} workflow.
#'
#' @param temp Temperature for which to calculate density (in degrees Celsius).
#' @param co2_frac The volume fraction of CO2 (from 0 to 0.99).
#' @param co2_rho Density of CO2 (\strong{in g/L}).
#'
#' @details
#' In this implementation ethanol is considered an incompressible fluid and the following equation (Poling et al., 2008) is
#' used to calculate density \eqn{\rho} in g/L:
#'
#' \deqn{\rho = C_1/C_2^{1+(1-T/C_3)^{C_4}} \times RMM_{EtOH}}
#'
#'  In this equation, \eqn{C_1} to \eqn{C_4} are constants: \eqn{C_1 = 1.6288}, \eqn{C_2 = 0.27469}, \eqn{C_3 = 514},
#'  \eqn{C_4 = 0.23178}, \eqn{T} is temperature in Kelvin, and \eqn{RMM_{EtOH}} is the molar mass of ethanol (46.068 g/mol).
#'  The same expression is listed and described in \strong{Eq. 3.14} (Rizza, 2014).
#'
#'  Density adjustment for CO2-Ethanol mixtures is carried out using the Linear Blend Rule. For example, when 6% ethanol is used
#'  as co-solvent (see also \strong{Eq. 3.13} in Rizza, 2014):
#'
#'  \eqn{1/\rho_f = 0.94/\rho_{CO2} + 0.06/\rho_{EtOH}}
#'
#' @references
#' Poling, B.E., Thomson, G.H., Friend, D.G., Rowley, R.L., Wilding, W.V. (2008), 'Physical and Chemical Data', In: Perry, R.H., Green, D.W. (eds.), \emph{Perry's Chemical Engineers Handbook}, McGraw-Hill, chapter 2.
#'
#' Rizza, C.S. (2014), \emph{Experiments and Modeling of Supercritical CO2 Extraction of Lipids from Microalgae}, MSc thesis, Universita Degli Studi Di Padova, Dipartimento Di Ingegneria Industriale.
#'
#' @return A named \code{numeric} vector containing densities of pure ethanol (\code{["etoh"]}) and its mixture with CO2 (\code{["co2_etoh"]}).
#' @export
#'
#' @examples
#' etoh_dens(55)
#' etoh_dens(55, 0.90, 880)
#'
#' @seealso \code{\link{bicmod}}
etoh_dens <- function(temp, co2_frac = 0, co2_rho = 0) { #Density MUST BE IN kg/m3 (g/L)!
  #Preliminary checks
  if(!is.numeric(temp)|length(temp)!=1) stop("Temperature 'temp' must be a single numeric value!")
  if(!is.numeric(co2_frac)|co2_frac<0|co2_frac>0.99) stop("The CO2 fraction 'co2_frac' must be between 0 and 0.99!")

  #Get pure EtOH density
  cost <- c(1.6288, 0.27469, 514, 0.23178)
  pm_etoh <- 46.068 #kg/kmol
  rho_etoh <- pm_etoh * cost[1]/cost[2]^(1+(1-(temp+273.15)/cost[3])^cost[4]) #kg/m3 (g/L)

  #If any CO2 is present, also calculate overall density via the Linear Blend rule
  if(co2_frac > 0 & co2_frac < 1 & co2_rho > 0) {
    rho_mix <- unname(1/(co2_frac/co2_rho + (1-co2_frac)/rho_etoh))
  } else rho_mix <- NA
  return(c(etoh = rho_etoh, co2_etoh = rho_mix))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Simplified and complete BIC model for SFE processes
#FUNCTION A1: Second extraction period of the SIMPLIFIED model
#The CER period (1st period) has no adjustable parameters
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Equation: Second extraction period of the simplified BIC model
#'
#' @description One of the equations used for the \strong{Broken and Intact Cells (BIC)} model workflow in \code{\link{bicmod}}.
#' See also \strong{Details} for more information.
#' \strong{This function manual is hidden from the Index.}
#'
#' @param c1,c2 Constants \eqn{C_1} and \eqn{C_2}.
#' @param x A \code{numeric} value or vector containing the input data (relative amount of solvent passed \eqn{q}; kg/kg insoluble solid).
#' @param xu Weight fraction (concentration) \eqn{x_u} in the untreated solid.
#'
#' @return The single \code{numeric} result of the evaluated equation - specifically, the extraction yield \eqn{e} (g/g insoluble solid).
#'
#' @details
#' The relevant equation describes the \strong{second period} of a \strong{simplified} BIC model (Sovova, 2005,
#' \strong{Eq. 56}; Rizza, 2014, \strong{Eq. 3.19}):
#' \deqn{e = x_u \times (1-C_1 \times exp(-C_2 \times q)) \text{ for } q > q_c}
#' Here, \eqn{e} is extraction yield, \eqn{x_u} is the fraction of solute in untreated solid, \eqn{q_c} is the relative
#' amount of solvent passed at the end of the Constant Extraction Period (CER; kg/kg of \strong{insoluble solid}),
#' while \eqn{C_1} and \eqn{C_2} are constants. The equation holds only after the CER, so \code{\link{bic_sm}} fits it
#' to the points after the CER (points \eqn{n} to \eqn{m}).
#'
#' Note that the CER period is considered completely linear such that \eqn{e = qy_s} where \eqn{y_s} is extract solubility
#' (in g/g; slope of best-fit line; Sovova, 2005, Eq. 55).
#'
#' @export
#' @keywords internal
#'
#' @references
#' Rizza, C.S. (2014), \emph{Experiments and Modeling of Supercritical CO2 Extraction of Lipids from Microalgae}, MSc thesis, Universita Degli Studi Di Padova, Dipartimento Di Ingegneria Industriale.
#'
#' Sovova, H. (2005), 'Mathematical model for supercritical fluid extraction of natural products and extraction curve evaluation', \emph{The Journal of Supercritical Fluids} \strong{33} (1), pp. 35-52, DOI: \url{https://doi.org/10.1016/j.supflu.2004.03.005}.
#'
#' Sovova, H. (2017), 'Broken-and-intact cell model for supercritical fluid extraction: Its origin and limits', \emph{The Journal of Supercritical Fluids} \strong{129}, pp. 3-8, DOI: \url{https://doi.org/10.1016/j.supflu.2017.02.014}.
#'
#' @export
#' @keywords internal
#'
#' @seealso \code{\link{bicmod}}, \code{\link{show_pars}}
fer_sim_eq <- function(c1, c2, x, xu) {
  res <- xu * (1 - c1 * exp(-c2 * x))
  return(res)
}


#' @title RMSE: Second extraction period of the simplified BIC model
#'
#' @description Calculates Round-Mean-Squared-Error (RMSE) for the BIC model equation in \code{\link{fer_sim_eq}}.
#' One of the equations used for the \strong{Broken and Intact Cells (BIC)} model workflow in \code{\link{bicmod}}.
#' Part of the \code{\link{bicmod}} workflow. \strong{This function manual is hidden from the Index.}
#'
#' @param alpha A \code{numeric} vector of length 2 containing constants \eqn{C_1} and \eqn{C_2} from \code{\link{fer_sim_eq}}.
#' @param x A \code{numeric} value or vector containing the input data (relative amount of solvent passed \eqn{q}; kg/kg insoluble solid).
#' @param xu Weight fraction (concentration) \eqn{x_u} in the untreated solid.
#' @param input A vector of \strong{observed} extraction yields \eqn{e}.
#'
#' @return The RMSE as a single \code{numeric} value \eqn{RMSE = \sum{\sqrt{(x_{model}-x_{observed})^2}/m}}.
#'
#' @references
#' Rizza, C.S. (2014), \emph{Experiments and Modeling of Supercritical CO2 Extraction of Lipids from Microalgae}, MSc thesis, Universita Degli Studi Di Padova, Dipartimento Di Ingegneria Industriale.
#'
#' Sovova, H. (2005), 'Mathematical model for supercritical fluid extraction of natural products and extraction curve evaluation', \emph{The Journal of Supercritical Fluids} \strong{33} (1), pp. 35-52, DOI: \url{https://doi.org/10.1016/j.supflu.2004.03.005}.
#'
#' Sovova, H. (2017), 'Broken-and-intact cell model for supercritical fluid extraction: Its origin and limits', \emph{The Journal of Supercritical Fluids} \strong{129}, pp. 3-8, DOI: \url{https://doi.org/10.1016/j.supflu.2017.02.014}.
#'
#' @export
#' @keywords internal
#'
#' @seealso \code{\link{fer_sim_eq}}, \code{\link{bicmod}}
fer_sim_err <- function(alpha, x, xu, input) {
  if(length(x)!=length(input)|!all(sapply(list(x,input), is.numeric))) stop("Arguments 'x' and 'input' must be numeric vectors of equal length!")
  res <- fer_sim_eq(alpha[1], alpha[2], x, xu)
  err <- sum(sqrt((res-input)^2)/length(input))
  return(err)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION A2: Same as A1 with 'cu' (solute content in the untreated solid, kg/kg of solid) as an additional parameter
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Equation: Second extraction period of the simplified BIC model ('cu' estimation)
#'
#' @description A modification of the simplified BIC model equation in \code{\link{fer_sim_eq}} used to estimate
#' \eqn{c_u}, the solute content of the untreated solid (kg/kg).
#' Part of the \code{\link{bicmod}} workflow. \strong{This function manual is hidden from the Index.}
#'
#' @param c1,c2,c3 Constants \eqn{C_1}, \eqn{C_2}, and \eqn{C_3}.
#' @param x A \code{numeric} value or vector containing the input data (relative amount of solvent passed \eqn{q}; kg/kg insoluble solid).
#' @param Ng Total dry mass \eqn{N} (solute + insoluble material; \strong{g}).
#'
#' @return The single \code{numeric} result of the evaluated equation - specifically, the extraction yield \eqn{e} (g/g insoluble solid).
#'
#' @references
#' Rizza, C.S. (2014), \emph{Experiments and Modeling of Supercritical CO2 Extraction of Lipids from Microalgae}, MSc thesis, Universita Degli Studi Di Padova, Dipartimento Di Ingegneria Industriale.
#'
#' Sovova, H. (2005), 'Mathematical model for supercritical fluid extraction of natural products and extraction curve evaluation', \emph{The Journal of Supercritical Fluids} \strong{33} (1), pp. 35-52, DOI: \url{https://doi.org/10.1016/j.supflu.2004.03.005}.
#'
#' Sovova, H. (2017), 'Broken-and-intact cell model for supercritical fluid extraction: Its origin and limits', \emph{The Journal of Supercritical Fluids} \strong{129}, pp. 3-8, DOI: \url{https://doi.org/10.1016/j.supflu.2017.02.014}.
#'
#' @export
#' @keywords internal
#'
#' @seealso \code{\link{fer_sim_eq}}, \code{\link{show_pars}}, \code{\link{bicmod}}
fer_sim_cu <- function(c1, c2, c3, x, Ng) {
  cu <- c3 / (1 + c3)
  N <- Ng / 1000
  Nmg <- (1 - cu) * Ng
  Nm <- Nmg / 1000
  y <- c3 * (1 - c1 * exp(-c2 * x)) * Nm / N
  return(y)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION B: Relative amount of expended solvent at the end of the CER
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Equation: Relative amount of expended solvent at the end of the CER (simplified BIC model)
#'
#' @description Part of the \code{\link{bicmod}} workflow. \strong{This function manual is hidden from the Index.}
#'
#' @param x A \code{numeric} vector of estimates of possible relative amounts of solvent expended at the end of the CER (\eqn{q}; kg/kg CO2).
#' @param xu Weight fraction (concentration) in the untreated solid \eqn{x_u}.
#' @param c1,c2 Constants \eqn{C_1} and \eqn{C_2}.
#' @param ys Extract solubility in CO2 (\eqn{y_s}; g/g).
#'
#' @return The single \code{numeric} result of the evaluated equation - specifically, relative amount of expended solvent at the
#' end of the CER (\eqn{q_m}; kg/kg insoluble solid).
#'
#' @details
#' The following equation calculates the relative amount of passed solvent (CO2) at the end of the Constant Extraction Rate (CER) period
#' (Rizza, 2014):
#' \deqn{q_m = x_u \times (1 - C_1 \times \exp{(-C_2 \times q)}) - q * y_s}
#'
#' @references
#' Rizza, C.S. (2014), \emph{Experiments and Modeling of Supercritical CO2 Extraction of Lipids from Microalgae}, MSc thesis, Universita Degli Studi Di Padova, Dipartimento Di Ingegneria Industriale.
#'
#' Sovova, H. (2005), 'Mathematical model for supercritical fluid extraction of natural products and extraction curve evaluation', \emph{The Journal of Supercritical Fluids} \strong{33} (1), pp. 35-52, DOI: \url{https://doi.org/10.1016/j.supflu.2004.03.005}.
#'
#' Sovova, H. (2017), 'Broken-and-intact cell model for supercritical fluid extraction: Its origin and limits', \emph{The Journal of Supercritical Fluids} \strong{129}, pp. 3-8, DOI: \url{https://doi.org/10.1016/j.supflu.2017.02.014}.
#'
#' @export
#' @keywords internal
#'
#' @seealso \code{\link{bicmod}}, \code{\link{show_pars}}
solv_sim <- function(x, xu, c1, c2, ys) {
  qsim <- xu * (1 - c1 * exp(-c2 * x)) - x * ys
  return(qsim)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION C: First extraction period (CER) of the CHARACTERISTIC TIMES model
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Equation: First extraction period (CER) of the characteristic times BIC model
#'
#' @description Part of the \code{\link{bicmod}} workflow. \strong{This function manual is hidden from the Index.}
#'
#' @param delta External mass transfer resistance (\eqn{\theta_e}; dimensionless).
#' @param t1 Extraction time \eqn{t_1} at the end of the CER period (min in \code{\link{bicmod}}; any time unit
#' consistent with \code{qspec}).
#' @param ys Extract solubility in CO2 (\eqn{y_s}; g/g).
#' @param qspec Specific solvent flow rate (\eqn{q' \text{ in } kg_{solvent}/kg_{solid}/min};
#' \code{\link{bic_ct}} uses \eqn{\dot{Q}/N \times 60} with \eqn{\dot{Q}} in kg/s; any rate per time unit of \code{t1}).
#'
#' @return The single \code{numeric} result of the evaluated equation - specifically, the extraction yield (g/g insoluble solid).
#'
#' @details
#' The equation estimates the extraction yield \eqn{e'} at the end of the CER for the Characteristic Times BIC model
#' (see also \strong{Eqn. 3.32} in Rizza, 2014):
#' \deqn{e' = y_s \times q' \times (1 - \exp{(-1/\theta_e)}) \text{ for } t \leq t_1}
#'
#' @references
#' Rizza, C.S. (2014), \emph{Experiments and Modeling of Supercritical CO2 Extraction of Lipids from Microalgae}, MSc thesis, Universita Degli Studi Di Padova, Dipartimento Di Ingegneria Industriale.
#'
#' Sovova, H. (2005), 'Mathematical model for supercritical fluid extraction of natural products and extraction curve evaluation', \emph{The Journal of Supercritical Fluids} \strong{33} (1), pp. 35-52, DOI: \url{https://doi.org/10.1016/j.supflu.2004.03.005}.
#'
#' Sovova, H. (2017), 'Broken-and-intact cell model for supercritical fluid extraction: Its origin and limits', \emph{The Journal of Supercritical Fluids} \strong{129}, pp. 3-8, DOI: \url{https://doi.org/10.1016/j.supflu.2017.02.014}.
#'
#' @export
#' @keywords internal
#'
#' @seealso \code{\link{bicmod}}, \code{\link{show_pars}}
cer_ct_eq <- function(delta, t1, ys, qspec) {
  res <- ys * qspec * t1 * (1 - exp(-1 / delta))
  return(res)
}

#' @title RMSE: First extraction period (CER) of the characteristic times BIC model
#'
#' @description Part of the \code{\link{bicmod}} workflow. \strong{This function manual is hidden from the Index.}
#'
#' @param delta External mass transfer resistance \eqn{\theta_e} (dimensionless).
#' @param t1 Extraction time at the end of the CER period \eqn{t_1} (min in \code{\link{bicmod}}; any time unit
#' consistent with \code{qspec}).
#' @param y1 A \code{numeric} vector of \strong{observed} yields \eqn{e} (g/g insoluble solid) up to the end of the CER period.
#' @param ys Extract solubility in CO2 (\eqn{y_s}; g/g).
#' @param qspec Specific solvent flow rate (\eqn{q' \text{ in } kg_{solvent}/kg_{solid}/min};
#' \code{\link{bic_ct}} uses \eqn{\dot{Q}/N \times 60} with \eqn{\dot{Q}} in kg/s; any rate per time unit of \code{t1}).
#'
#' @return The RMSE as a single \code{numeric} value \eqn{RMSE = \sum{\sqrt{(x_{model}-x_{observed})^2}/m}}.
#'
#' @export
#' @keywords internal
#'
#' @seealso \code{\link{cer_ct_eq}}, \code{\link{bicmod}}, \code{\link{show_pars}}
cer_ct_err <- function(delta, t1, y1, ys, qspec) {
  y <- cer_ct_eq(delta, t1, ys, qspec)
  err <- 100 * sum(abs((y - y1) / y1)) / length(y1)
  return(err)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION D1: Second extraction period (FER) of the CHARACTERISTIC TIMES model
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Equation: Second extraction period (FER) of the characteristic times BIC model
#'
#' @description Part of the \code{\link{bicmod}} workflow. \strong{This function manual is hidden from the Index.}
#'
#' @param G Initial fraction of solute in open (broken) cells \eqn{G}.
#' @param ti Characteristic time of the solid phase mass transfer (\eqn{t_i}; min in \code{\link{bicmod}}; any time
#' unit, the same for \code{ti}, \code{t2} and \code{t1}).
#' @param t2 A \code{numeric} vector of extraction time (\eqn{t}; min in \code{\link{bicmod}}; same unit as \code{ti}).
#' @param cu Solute content in the untreated solid (\eqn{c_u}; kg/kg), i.e. maximum possible yield as a \strong{fraction}.
#' @param t1 Extraction time at the end of the CER (\eqn{t_1}; min in \code{\link{bicmod}}; same unit as \code{ti}).
#'
#' @return The single \code{numeric} result of the evaluated equation - specifically, the extraction yield (\eqn{e'}; g/g insoluble solid).
#'
#' @details
#' The Falling Extraction Rate (FER) period of the Characteristic Times BIC model is defined as (Sovova, 2012,
#' \strong{Eq. 16}; see also \strong{Eq. 3.33} in Rizza, 2014):
#' \deqn{e' = c_u \times (1 - (1 - G) \times \exp{(-(t - t_1)/t_i)}) \text { for } t > t_1}
#'
#' The end of the CER, \eqn{t_1}, is not a free parameter: in Sovova (2012, Eq. 16) it follows from \eqn{G} and
#' \eqn{\theta_f} as \eqn{t_1 = Gc_u/(y_s[1 - \exp(-1/\theta_f)]q')}, where the CER line reaches \eqn{e' = Gc_u}.
#' \code{\link{bic_ct}} uses this \eqn{t_1} both in the fit and in the predictions.
#'
#' @references
#' Sovova, H. (2012), 'Steps of supercritical fluid extraction of natural products and their characteristic times', \emph{The Journal of Supercritical Fluids} \strong{66}, pp. 73-79, DOI: \url{https://doi.org/10.1016/j.supflu.2011.11.004}.
#'
#' Rizza, C.S. (2014), \emph{Experiments and Modeling of Supercritical CO2 Extraction of Lipids from Microalgae}, MSc thesis, Universita Degli Studi Di Padova, Dipartimento Di Ingegneria Industriale.
#'
#' Sovova, H. (2005), 'Mathematical model for supercritical fluid extraction of natural products and extraction curve evaluation', \emph{The Journal of Supercritical Fluids} \strong{33} (1), pp. 35-52, DOI: \url{https://doi.org/10.1016/j.supflu.2004.03.005}.
#'
#' Sovova, H. (2017), 'Broken-and-intact cell model for supercritical fluid extraction: Its origin and limits', \emph{The Journal of Supercritical Fluids} \strong{129}, pp. 3-8, DOI: \url{https://doi.org/10.1016/j.supflu.2017.02.014}.
#'
#' @export
#' @keywords internal
#'
#' @seealso \code{\link{bicmod}}, \code{\link{show_pars}}
fer_ct_eq <- function(G, ti, t2, cu, t1) {
  res <- cu * (1 - (1 - G) * exp(-(t2 - t1[length(t1)]) / ti))
  return(res)
}

#' @title RMSE: Second extraction period (FER) of the characteristic times BIC model
#'
#' @description Part of the \code{\link{bicmod}} workflow. \strong{This function manual is hidden from the Index.}
#'
#' @param zeta A \code{numeric} vector of length 2 containing the characteristic time of solid phase mass transfer \eqn{t_i}
#' (min in \code{\link{bicmod}}; any time unit consistent with \code{qspec}) and
#' the initial fraction of solute in open (broken) cells \eqn{G}, \strong{in that order}.
#' @param t2 Extraction time at the end of the second extraction period (\eqn{t}; min in \code{\link{bicmod}}; any
#' time unit consistent with \code{qspec}).
#' @param y2 A \code{numeric} vector of \strong{observed} yields \eqn{e'} after the CER.
#' @param cu Solute content in the untreated solid (\eqn{c_u}; kg/kg), i.e. maximum possible yield as a \strong{fraction}.
#' @param t1 Extraction time at the end of the CER (\eqn{t_1}; min in \code{\link{bicmod}}; any time unit consistent
#' with \code{qspec}). Used only when \code{ys}, \code{qspec} and \code{thetaf} are not all given.
#' @param ys,qspec,thetaf \strong{Optional} extract solubility (\eqn{y_s}; g/g), specific solvent flow rate
#' (\eqn{q'}; kg/kg/min in \code{\link{bicmod}}) and external mass transfer resistance (\eqn{\theta_f}). When all
#' three are given, \eqn{t_1} is tied to \eqn{G} as in Sovova (2012, Eq. 16), \eqn{t_1 = Gc_u/(y_s[1 - \exp(-1/\theta_f)]q')}, and points with
#' \eqn{t \le t_1} are predicted with the CER line (\code{\link{cer_ct_eq}}). Values of \eqn{G} outside (0, 1) or
#' \eqn{t_i \le 0} then return a large error (\code{1e10}).
#'
#' @return The Average Absolute Relative Deviation (AARD, %) of the model from \code{y2} as a single \code{numeric} value.
#'
#' @references
#' Sovova, H. (2012), 'Steps of supercritical fluid extraction of natural products and their characteristic times', \emph{The Journal of Supercritical Fluids} \strong{66}, pp. 73-79, DOI: \url{https://doi.org/10.1016/j.supflu.2011.11.004}.
#'
#' @export
#' @keywords internal
#'
#' @seealso \code{\link{fer_ct_eq}}, \code{\link{bicmod}}, \code{\link{show_pars}}
fer_ct_err <- function(zeta, t2, y2, cu, t1, ys = NULL, qspec = NULL, thetaf = NULL) {
  y <- .ct_pred(zeta[2], zeta[1], t2, cu, t1, ys, qspec, thetaf)
  if (is.null(y)) return(1e10)
  err <- 100 * sum(abs((y - y2) / y2)) / length(y2)
  if (!is.finite(err)) 1e10 else err
}

# Characteristic-times model prediction at times t: with ys, qspec and thetaf given, t1 = G*cu/(ys*(1-exp(-1/thetaf))*qspec)
# (Sovova 2012, Eq. 16) and t <= t1 lies on the CER line; otherwise the FER branch with the given t1 (old behaviour).
# Returns NULL for G outside (0, 1) or ti <= 0 in the tied form.
.ct_pred <- function(G, ti, t, cu, t1, ys = NULL, qspec = NULL, thetaf = NULL) {
  if (is.null(ys) || is.null(qspec) || is.null(thetaf)) return(fer_ct_eq(G, ti, t, cu, t1))
  if (!is.finite(G) || !is.finite(ti) || G <= 0 || G >= 1 || ti <= 0) return(NULL)
  tp <- G * cu / (ys * qspec * (-expm1(-1 / thetaf)))
  ifelse(t <= tp, cer_ct_eq(thetaf, t, ys, qspec), fer_ct_eq(G, ti, t, cu, tp))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION D2: Same as D1 with 'cu' as an additional parameter
#The CER for CHARACTERISTIC TIMES model does not change to estimate 'cu'
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Equation: Second extraction period (FER) of the characteristic times BIC model ('cu' estimation)
#'
#' @description Part of the \code{\link{bicmod}} workflow. \strong{This function manual is hidden from the Index.}
#'
#' @param zeta A \code{numeric} vector of length 2 containing the characteristic time of solid phase mass transfer \eqn{t_i}
#' (min in \code{\link{bicmod}}; any time unit consistent with \code{qspec}) and
#' the initial fraction of solute in open (broken) cells (\eqn{G}), in that order.
#' @param t2 Extraction time at the end of the second extraction period (\eqn{t}; min in \code{\link{bicmod}}; any
#' time unit consistent with \code{qspec}).
#' @param y2 A \code{numeric} vector of \strong{observed} yields after the CER \eqn{e'}.
#' @param t1 Extraction time at the end of the CER (\eqn{t_1}; min in \code{\link{bicmod}}; any time unit consistent
#' with \code{qspec}).
#' @param ys,qspec,thetaf \strong{Optional}; as in \code{\link{fer_ct_err}} (\eqn{t_1} tied to \eqn{G} and \eqn{c_u}).
#'
#' @return The Average Absolute Relative Deviation (AARD, %) as a single \code{numeric} value.
#'
#' @references
#' Rizza, C.S. (2014), \emph{Experiments and Modeling of Supercritical CO2 Extraction of Lipids from Microalgae}, MSc thesis, Universita Degli Studi Di Padova, Dipartimento Di Ingegneria Industriale.
#'
#' Sovova, H. (2005), 'Mathematical model for supercritical fluid extraction of natural products and extraction curve evaluation', \emph{The Journal of Supercritical Fluids} \strong{33} (1), pp. 35-52, DOI: \url{https://doi.org/10.1016/j.supflu.2004.03.005}.
#'
#' Sovova, H. (2017), 'Broken-and-intact cell model for supercritical fluid extraction: Its origin and limits', \emph{The Journal of Supercritical Fluids} \strong{129}, pp. 3-8, DOI: \url{https://doi.org/10.1016/j.supflu.2017.02.014}.
#'
#' @export
#' @keywords internal
#'
#' @seealso \code{\link{fer_ct_eq}}, \code{\link{fer_ct_err}}, \code{\link{bicmod}}, \code{\link{show_pars}}
fer_ct_err_cu <- function(zeta, t2, y2, t1, ys = NULL, qspec = NULL, thetaf = NULL) {
  y <- .ct_pred(zeta[2], zeta[1], t2, zeta[3], t1, ys, qspec, thetaf)
  if (is.null(y)) return(1e10)
  err <- 100 * sum(abs((y - y2) / y2)) / length(y2)
  if (!is.finite(err)) 1e10 else err
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION E1: First extraction period (CER) of the COMPLETE model
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Equation: First extraction period (CER) of the complete BIC model
#'
#' @description Part of the \code{\link{bicmod}} workflow. \strong{This function manual is hidden from the Index.}
#'
#' @param iota Fluid phase mass transfer coefficient (\eqn{k_f}; m/s).
#' @param q1 Relative amount of passed solvent at the end of the CER (\eqn{q \text{ in } kg_{solvent}/kg_{insoluble solid}}).
#' @param a0 Specific surface area per unit volume of extraction bed (\eqn{a_0}; 1/m).
#' @param gam Solvent to matrix ratio in the bed (\eqn{\gamma \text{ in } kg_{solvent}/kg_{insoluble solid}}).
#' @param porosity Bed porosity (\eqn{\varepsilon}; dimensionless).
#' @param qaver Average solvent flow rate (\eqn{\dot{Q}}; kg/s).
#' @param Nm Mass of insoluble material (\eqn{N_m}; \strong{kg}, consistent with \code{qaver} in kg/s).
#' @param ys Extract solubility in CO2 (\eqn{y_s}; g/g).
#'
#' @return The single \code{numeric} result of the evaluated equation - specifically, the extraction yield \eqn{e} (g/g insoluble solid).
#'
#' @details
#' The Constant Extraction Rate (CER) period of the complete model (the approximate solution of Sovova, 1994, written as
#' Sovova, 2005, \strong{Eq. 58}) is calculated as follows (see also \strong{Eq. 3.27} in Rizza, 2014):
#' \deqn{e = q \times y_s \times (1 - \exp{(-1/\theta_e)}) \text{ for } 0 \leq q \leq q_m}
#'
#' In the above equation, \eqn{q_m} is the relative amount of passed solvent at the end of the CER
#' and the external mass transfer resistance \eqn{\theta_e} is defined as (see also \strong{Eq 3.23} in Rizza, 2014):
#' \deqn{\theta_e = (\varepsilon \times \dot{Q})/(\gamma \times k_f \times a_0 \times N_m)}
#'
#' @references
#' Sovova, H. (1994), 'Rate of the vegetable oil extraction with supercritical CO2 - I. Modelling of extraction curves',
#' \emph{Chemical Engineering Science} \strong{49} (3), pp. 409-414, DOI: \url{https://doi.org/10.1016/0009-2509(94)87012-8}.
#'
#' Rizza, C.S. (2014), \emph{Experiments and Modeling of Supercritical CO2 Extraction of Lipids from Microalgae}, MSc thesis, Universita Degli Studi Di Padova, Dipartimento Di Ingegneria Industriale.
#'
#' Sovova, H. (2005), 'Mathematical model for supercritical fluid extraction of natural products and extraction curve evaluation', \emph{The Journal of Supercritical Fluids} \strong{33} (1), pp. 35-52, DOI: \url{https://doi.org/10.1016/j.supflu.2004.03.005}.
#'
#' Sovova, H. (2017), 'Broken-and-intact cell model for supercritical fluid extraction: Its origin and limits', \emph{The Journal of Supercritical Fluids} \strong{129}, pp. 3-8, DOI: \url{https://doi.org/10.1016/j.supflu.2017.02.014}.
#'
#' @export
#' @keywords internal
#'
#' @seealso \code{\link{bicmod}}, \code{\link{show_pars}}
cer_cmp_eq <- function(iota, q1, a0, gam, porosity, qaver, Nm, ys) {
  res <- q1 * ys * (1 - exp(-1 / (porosity * qaver / (gam * iota * a0 * Nm))))
  return(res)
}

#' @title RMSE: First extraction period (CER) of the complete BIC model
#'
#' @description Part of the \code{\link{bicmod}} workflow. \strong{This function manual is hidden from the Index.}
#'
#' @param iota Fluid phase mass transfer coefficient (\eqn{k_f}; m/s).
#' @param q1 Relative amount of passed solvent at the end of the CER (\eqn{q \text{ in } kg_{solvent}/kg_{insoluble solid}}).
#' @param y1 Yield (\eqn{e}; g/g insoluble solid) at the end of the CER.
#' @param a0 Specific surface area per unit volume of extraction bed (\eqn{a_0}; 1/m).
#' @param gam Solvent to matrix ratio in the bed (\eqn{\gamma \text{ in } kg_{solvent}/kg_{insoluble solid}}).
#' @param porosity Bed porosity (\eqn{\varepsilon}; dimensionless).
#' @param qaver Average solvent flow rate (\eqn{\dot{Q}}; kg/s).
#' @param Nm Mass of insoluble material (\eqn{N_m}; \strong{kg}).
#' @param ys Extract solubility in CO2 (\eqn{y_s}; g/g).
#'
#' @return The Average Absolute Relative Deviation (AARD, %) as a single \code{numeric} value.
#'
#' @references
#' Rizza, C.S. (2014), \emph{Experiments and Modeling of Supercritical CO2 Extraction of Lipids from Microalgae}, MSc thesis, Universita Degli Studi Di Padova, Dipartimento Di Ingegneria Industriale.
#'
#' Sovova, H. (2005), 'Mathematical model for supercritical fluid extraction of natural products and extraction curve evaluation', \emph{The Journal of Supercritical Fluids} \strong{33} (1), pp. 35-52, DOI: \url{https://doi.org/10.1016/j.supflu.2004.03.005}.
#'
#' Sovova, H. (2017), 'Broken-and-intact cell model for supercritical fluid extraction: Its origin and limits', \emph{The Journal of Supercritical Fluids} \strong{129}, pp. 3-8, DOI: \url{https://doi.org/10.1016/j.supflu.2017.02.014}.
#'
#' @export
#' @keywords internal
#'
#' @seealso \code{\link{bicmod}}, \code{\link{show_pars}}
cer_cmp_err <- function(iota, q1, y1, a0, gam, porosity, qaver, Nm, ys) {
  y <- cer_cmp_eq(iota, q1, a0, gam, porosity, qaver, Nm, ys)
  err <- 100 * sum(abs((y - y1) / y1)) / length(y1)
  return(err)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION E2: Same as E1 with 'cu' as an additional parameter
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Equation: First extraction period (CER) of the complete BIC model ('cu' estimation)
#'
#' @description Part of the \code{\link{bicmod}} workflow. \strong{This function manual is hidden from the Index.}
#'
#' @param iota Fluid phase mass transfer coefficient (\eqn{k_f}; m/s).
#' @param q1 Relative amount of passed solvent at the end of the CER (\eqn{q \text{ in } kg_{solvent}/kg_{insoluble solid}}).
#' @param y1 Yield (\eqn{e}; g/g insoluble solid) at the end of the CER.
#' @param a0 Specific surface area per unit volume of extraction bed (\eqn{a_0}; 1/m).
#' @param gam Solvent to matrix ratio in the bed (\eqn{\gamma \text{ in } kg_{solvent}/kg_{insoluble solid}}).
#' @param porosity Bed porosity (\eqn{\varepsilon}; dimensionless).
#' @param qaver Average solvent flow rate (\eqn{\dot{Q}}; kg/s).
#' @param Ng Total dry mass of solute + insoluble material (\eqn{N}; g).
#' @param ys Extract solubility in CO2 (\eqn{y_s}; g/g).
#' @param xup Weight fraction (concentration) in the untreated solid \eqn{x_u}.
#'
#' @return The Average Absolute Relative Deviation (AARD, %) as a single \code{numeric} value.
#'
#' @references
#' Rizza, C.S. (2014), \emph{Experiments and Modeling of Supercritical CO2 Extraction of Lipids from Microalgae}, MSc thesis, Universita Degli Studi Di Padova, Dipartimento Di Ingegneria Industriale.
#'
#' Sovova, H. (2005), 'Mathematical model for supercritical fluid extraction of natural products and extraction curve evaluation', \emph{The Journal of Supercritical Fluids} \strong{33} (1), pp. 35-52, DOI: \url{https://doi.org/10.1016/j.supflu.2004.03.005}.
#'
#' Sovova, H. (2017), 'Broken-and-intact cell model for supercritical fluid extraction: Its origin and limits', \emph{The Journal of Supercritical Fluids} \strong{129}, pp. 3-8, DOI: \url{https://doi.org/10.1016/j.supflu.2017.02.014}.
#'
#' @export
#' @keywords internal
#'
#' @seealso \code{\link{bicmod}}, \code{\link{show_pars}}
cer_cmp_cu <- function(iota, q1, y1, a0, gam, porosity, qaver, Ng, ys, xup) {
  cu <- xup / (1 + xup)
  N <- Ng / 1000
  Nmg <- (1 - cu) * Ng
  Nm <- Nmg / 1000
  y <- cer_cmp_eq(iota, q1, a0, gam, porosity, qaver, Nm, ys) * Nm / N
  err <- 100 * sum(abs((y - y1) / y1)) / length(y1)
  return(err)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION F1: Second (FER) and third (DC) periods of the COMPLETE model
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Equation: Second (FER) and third (DC) periods of the complete BIC model
#'
#' @description Part of the \code{\link{bicmod}} workflow. \strong{This function manual is hidden from the Index.}
#'
#' @param r Grinding efficiency (\eqn{r}; fraction of broken cells).
#' @param ksas The solid-phase mass transfer parameter of the complete model, \eqn{k_sa_0} (1/s): the product of the
#' solid phase mass transfer coefficient \eqn{k_s} (m/s) and the specific surface area \eqn{a_0} (1/m), as in
#' Sovova (1994). The argument name is kept for backward compatibility; the value is \strong{not} \eqn{k_sa_s} of the
#' simplified model (\eqn{k_sa_s \approx k_sa_0(1-r)}, Sovova 2005, p. 47). \code{\link{bic_cmp}} reports it as \code{"ksa0"}.
#' @param x1,x2,x3 Relative amounts of expended solvent spanning the CER, FER, and DC, respectively (\eqn{q_m}, \eqn{q_n}, \eqn{q},
#' respectively; kg/kg insoluble solid). The first two parameters are optional (\code{NA} by default).
#' @param kf Fluid phase mass transfer coefficient (\eqn{k_f}; m/s).
#' @param xu Weight fraction (concentration) in the untreated solid \eqn{x_u}.
#' @param ys Extract solubility in CO2 (\eqn{y_s}; g/g).
#' @param porosity Bed porosity (\eqn{\varepsilon}; dimensionless).
#' @param qaver Average solvent flow rate (\eqn{\dot{Q}}; kg/s).
#' @param gam Solvent to matrix ratio in the bed (\eqn{\gamma \text{ in } kg_{solvent}/kg_{insoluble solid}}).
#' @param Nm Mass of insoluble material (\eqn{N_m}; \strong{kg}, consistent with \code{qaver} in kg/s).
#' @param a0 Specific surface area per unit volume of extraction bed (\eqn{a_0}; 1/m).
#' @param out One of \code{"final"} (default) or \code{"all"}. Determines which results are reported in the output (see \strong{Value}).
#'
#' @return When \code{out} is set to \code{"final"}, returns a \code{numeric} value/vector of yields spanning the DC region.
#' If \code{out} is \code{"all"}, a \code{list} is returned containing the following named elements:
#' \enumerate{
#' \item \strong{$pars}: A named \code{numeric} vector of parameters calculated as part of the evaluation.
#' \item \strong{$y1; $y2; $y3}: Vectors of calculated yields (kg/kg insoluble solid) spanning the CER, FER, and DC regions of the
#' extraction curve, respectively.
#' }
#'
#' @details
#' The complete model of \code{\link{bicmod}} is the approximate analytical solution of the Sovova (1994)
#' broken-and-intact cells model, in the notation of Sovova (2005, \strong{Eqs. 58-59}; the same equations are
#' \strong{Eqs. 3.27-3.29} in Rizza, 2014). It is a plug-flow model for solubility-limited (free) solute, in which the
#' solid-phase flux is related to the whole particle volume through \eqn{k_sa_0}. It is \strong{not} the numerical
#' "complete model" (n mixers, extraction Types A-D) of Sovova (2005). The three periods are
#' \deqn{e \text{ (CER)} = q y_s [1 - \exp(-1/\theta_e)] \text{ for } 0 \leq q < q_m}
#' \deqn{e \text{ (FER)} = q \times y_s - r \times x_u \times \theta_e \times \exp{(\beta/\theta_e \times \ln{\{1 + 1/r \times (\exp{[\frac{q - q_m}{\gamma \times \theta_i}]}-1)\}}-1/\theta_e)} \text{ for } q_m \leq q< q_n}
#' \deqn{e \text{ (DC)} = x_u \times [1 - \beta \times \ln{\{1 + (1 - r) \times [\exp{(1/\beta)}-1] \times \exp{(-\frac{q - q_m}{\gamma \times \theta_i})}\}}] \text{ for } q \geq q_n}
#'
#' Herein, the coefficient \eqn{\beta} is used to simplify equation expression and is defined as
#' (Sovova, 2005, Eq. 59; see also \strong{Eq. 3.26} in Rizza, 2014):
#' \deqn{\beta = (\gamma \times \theta_i \times y_s)/x_u}
#'
#' The internal and external mass transfer resistances (\eqn{\theta_i} and \eqn{\theta_e}, respectively) are defined as
#' (Sovova, 2005, Eq. 54 with \eqn{k_sa_0} in place of \eqn{k_sa_s}; see also \strong{Eqs. 3.22} and \strong{3.23} in Rizza, 2014):
#' \deqn{\theta_i = ((1-\varepsilon) \times \dot{Q})/(\gamma \times k_sa_0 \times N_m)}
#' \deqn{\theta_e = (\varepsilon \times \dot{Q})/(\gamma \times k_f \times a_0 \times N_m)}
#'
#' Finally, the relative amounts of solvent expended at the end of the CER and FER (\eqn{q_m} and \eqn{q_n}, respectively) is calculated via
#' (Sovova, 2005, Eq. 59; see also \strong{Eqs. 3.24} and \strong{3.25} in Rizza, 2014):
#' \deqn{q_m = (r \times x_u \times \theta_e)/y_s}
#' \deqn{q_n = q_m + \gamma \times \theta_i \times \ln{[1 - r + r \times \exp{(1/\beta)}]}}
#'
#' The expressions are evaluated in algebraically equivalent, overflow-free forms (e.g.
#' \eqn{\ln[1 - r + r e^{1/\beta}] = 1/\beta + \ln[r + (1-r)e^{-1/\beta}]}), so that small \eqn{\beta}
#' (large \eqn{1/\beta}) no longer returns \code{NaN}. The curve is continuous at \eqn{q_m} and \eqn{q_n}.
#'
#' @references
#' Rizza, C.S. (2014), \emph{Experiments and Modeling of Supercritical CO2 Extraction of Lipids from Microalgae}, MSc thesis, Universita Degli Studi Di Padova, Dipartimento Di Ingegneria Industriale.
#'
#' Sovova, H. (1994), 'Rate of the vegetable oil extraction with supercritical CO2 - I. Modelling of extraction curves',
#' \emph{Chemical Engineering Science} \strong{49} (3), pp. 409-414, DOI: \url{https://doi.org/10.1016/0009-2509(94)87012-8}.
#'
#' Sovova, H. (2005), 'Mathematical model for supercritical fluid extraction of natural products and extraction curve evaluation', \emph{The Journal of Supercritical Fluids} \strong{33} (1), pp. 35-52, DOI: \url{https://doi.org/10.1016/j.supflu.2004.03.005}.
#'
#' Sovova, H. (2017), 'Broken-and-intact cell model for supercritical fluid extraction: Its origin and limits', \emph{The Journal of Supercritical Fluids} \strong{129}, pp. 3-8, DOI: \url{https://doi.org/10.1016/j.supflu.2017.02.014}.
#'
#' @export
#' @keywords internal
#'
#' @seealso \code{\link{bicmod}}, \code{\link{bic_cmp}}, \code{\link{show_pars}}
fer_cmp_eq <- function(r, ksas, x3, kf, xu, ys, porosity, qaver, gam, Nm, a0, out = "final", x1 = NA, x2 = NA) { #"final" "all"
  if(!any(c("final","all") %in% out)) stop("Argument 'out' must be one of: 'final' or 'all'!")

  p <- .bic_cmp_pars(r, ksas, kf, xu, ys, porosity, qaver, gam, Nm, a0)
  thetae <- p$thetae; thetai <- p$thetai; qm <- p$qm; betam <- p$beta; qn <- p$qn

  y1 <- if(!any(is.na(x1))) -x1 * ys * expm1(-1 / thetae) else NA
  y2 <- if(!any(is.na(x2))) .bic_fer(x2, r, xu, ys, thetae, thetai, qm, betam, gam) else NA
  y3 <- .bic_dc((x3 - qm) / (gam * thetai), r, betam, xu)
  res <- if(out=="all") list(pars = c(thetae = unname(thetae), thetai = unname(thetai), qm = unname(qm), betam = unname(betam), qn = unname(qn)),
                             y1 = y1, y2 = y2, y3 = y3) else y3
  return(res)
}

# ---- Numerically stable building blocks of Sovova (2005) Eq. 58-59 (complete model; internal) ----
# Derived quantities: theta_e, theta_i (Eq. 54 with ks*a0), q_m, beta, q_n (Eq. 59). q_n uses
# ln(1 - r + r e^(1/beta)) = 1/beta + ln(r + (1 - r) e^(-1/beta)), which does not overflow for small beta.
.bic_cmp_pars <- function(r, ksa0, kf, xu, ys, porosity, qaver, gam, Nm, a0) {
  thetae <- porosity * qaver / (gam * kf * a0 * Nm)
  qm <- r * xu * thetae / ys
  thetai <- (1 - porosity) * qaver / (gam * ksa0 * Nm)
  beta <- gam * thetai * ys / xu
  qn <- qm + gam * thetai * (1 / beta + log(r + (1 - r) * exp(-1 / beta)))
  list(thetae = thetae, thetai = thetai, qm = qm, beta = beta, qn = qn)
}
# log(1 + exp(u)) without overflow
.log1pexp <- function(u) {
  out <- u
  lo <- !is.na(u) & u <= 30
  hi <- !is.na(u) & u > 30
  out[lo] <- log1p(exp(u[lo]))
  out[hi] <- u[hi] + log1p(exp(-u[hi]))
  out
}
# L(z) = ln[1 + (e^z - 1)/r]; for z >= 0 as z + log1p((r - 1) e^-z) - ln r (no overflow of e^z)
.bic_L <- function(z, r) {
  if (!length(z)) return(numeric(0))
  n <- max(length(z), length(r)); z <- rep_len(z, n); r <- rep_len(r, n)
  out <- rep(NA_real_, n)
  pos <- !is.na(z) & !is.na(r) & z >= 0
  neg <- !is.na(z) & !is.na(r) & z < 0
  out[pos] <- z[pos] + log1p((r[pos] - 1) * exp(-z[pos])) - log(r[pos])
  out[neg] <- log1p(expm1(z[neg]) / r[neg])
  out
}
# FER branch of Eq. 58: e = ys q - r xu theta_e exp[(beta L - 1)/theta_e], z = (q - q_m)/(gamma theta_i)
.bic_fer <- function(q, r, xu, ys, thetae, thetai, qm, beta, gam) {
  if (!length(q)) return(numeric(0))
  z <- (q - qm) / (gam * thetai)
  ys * q - r * xu * thetae * exp((beta * .bic_L(z, r) - 1) / thetae)
}
# DC branch of Eq. 58: e = xu {1 - beta ln[1 + (1 - r)(e^(1/beta) - 1) e^-z]}, evaluated as
# xu [1 - beta log1pexp(lnX)], lnX = ln(1 - r) + 1/beta + ln(1 - e^(-1/beta)) - z (r <= 1). r > 1 (unphysical) keeps
# the direct expression.
.bic_dc <- function(z, r, beta, xu) {
  if (!length(z)) return(numeric(0))
  n <- max(length(z), length(r), length(beta), length(xu))
  z <- rep_len(z, n); r <- rep_len(r, n); beta <- rep_len(beta, n); xu <- rep_len(xu, n)
  out <- rep(NA_real_, n)
  ok <- !is.na(r) & r <= 1
  if (any(ok)) {
    a <- 1 / beta[ok]
    lnX <- log1p(-r[ok]) + a + log(-expm1(-a)) - z[ok]
    out[ok] <- xu[ok] * (1 - beta[ok] * .log1pexp(lnX))
  }
  nok <- !is.na(r) & r > 1
  if (any(nok)) out[nok] <- xu[nok] * (1 - beta[nok] * log(1 + (1 - r[nok]) * (exp(1 / beta[nok]) - 1) * exp(-z[nok])))
  out
}

# Bounded least-squares refinement (stats::nls, "port") of a robust nlrob() estimate on the same data and bounds.
# Returns the coefficients, or NULL when nls fails. Used by bic_sm() and bic_cmp() as an extra candidate.
.bic_ls_refine <- function(formula, data, start, lower, upper) {
  pn <- names(start)
  lo <- lower[pn]; up <- upper[pn]
  if (length(pn) == 0 || any(is.na(lo)) || any(is.na(up))) return(NULL)
  start <- pmin(pmax(start, lo), up)
  f <- try(suppressWarnings(stats::nls(formula, data = data, start = as.list(start), algorithm = "port",
                                      lower = lo, upper = up,
                                      control = stats::nls.control(maxiter = 200, warnOnly = TRUE))), silent = TRUE)
  if (inherits(f, "try-error")) return(NULL)
  cf <- stats::coef(f)
  if (!all(is.finite(cf))) return(NULL)
  cf
}

# Complete model (Sovova 2005 Eq. 58-59 = approximate Sovova 1994 model), all three periods, evaluated piecewise at q
# (any order). Used as the fitting objective, for the reported predictions and by predict_bic(), so that the fitted,
# reported and scored curves are the same function. All arguments are recycled to length(q). Internal (not exported).
cmp3_eq <- function(r, ksa0, q, kf, xu, ys, porosity, qaver, gam, Nm, a0) {
  n <- length(q)
  if (!n) return(numeric(0))
  rl <- function(v) rep_len(as.numeric(v), n)
  q <- as.numeric(q)
  r <- rl(r); ksa0 <- rl(ksa0); kf <- rl(kf); xu <- rl(xu); ys <- rl(ys); porosity <- rl(porosity)
  qaver <- rl(qaver); gam <- rl(gam); Nm <- rl(Nm); a0 <- rl(a0)
  p <- .bic_cmp_pars(r, ksa0, kf, xu, ys, porosity, qaver, gam, Nm, a0)
  out <- rep(NA_real_, n)
  i1 <- which(q < p$qm)
  i2 <- which(q >= p$qm & q < p$qn)
  i3 <- which(q >= p$qn)
  out[i1] <- -q[i1] * ys[i1] * expm1(-1 / p$thetae[i1])
  out[i2] <- .bic_fer(q[i2], r[i2], xu[i2], ys[i2], p$thetae[i2], p$thetai[i2], p$qm[i2], p$beta[i2], gam[i2])
  out[i3] <- .bic_dc((q[i3] - p$qm[i3]) / (gam[i3] * p$thetai[i3]), r[i3], p$beta[i3], xu[i3])
  out
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION F2: Same as F1 with 'cu' as an additional parameter
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Equation: Second (FER) and third (DC) periods of the complete BIC model ('cu' estimation)
#'
#' @description Part of the \code{\link{bicmod}} workflow. \strong{This function manual is hidden from the Index.}
#'
#' @param r Grinding efficiency \eqn{r} (fraction of broken cells).
#' @param ksas The complete-model solid-phase parameter \eqn{k_sa_0} (1/s; Sovova 1994), as in \code{\link{fer_cmp_eq}}
#' (argument name kept for backward compatibility).
#' @param xu Weight fraction (concentration) in the untreated solid \eqn{x_u}.
#' @param x Relative amount of expended solvent spanning the DC (\eqn{q}; kg/kg insoluble solid).
#' @param kf Fluid phase mass transfer coefficient (\eqn{k_f}; m/s).
#' @param ys Extract solubility in CO2 (\eqn{y_s}; g/g).
#' @param porosity Bed porosity (\eqn{\varepsilon}; dimensionless).
#' @param qaver Average solvent flow rate (\eqn{\dot{Q}}; kg/s).
#' @param gam Solvent to matrix ratio in the bed (\eqn{\gamma \text{ in } kg_{solvent}/kg_{insoluble solid}}).
#' @param a0 Specific surface area per unit volume of extraction bed (\eqn{a_0}; 1/m).
#' @param Ng Total dry mass \eqn{N} (solute + insoluble material; g).
#'
#' @return The single \code{numeric} result of the evaluated equation - specifically, the extraction yield \eqn{e} (g/g insoluble solid).
#'
#' @references
#' Rizza, C.S. (2014), \emph{Experiments and Modeling of Supercritical CO2 Extraction of Lipids from Microalgae}, MSc thesis, Universita Degli Studi Di Padova, Dipartimento Di Ingegneria Industriale.
#'
#' Sovova, H. (2005), 'Mathematical model for supercritical fluid extraction of natural products and extraction curve evaluation', \emph{The Journal of Supercritical Fluids} \strong{33} (1), pp. 35-52, DOI: \url{https://doi.org/10.1016/j.supflu.2004.03.005}.
#'
#' Sovova, H. (2017), 'Broken-and-intact cell model for supercritical fluid extraction: Its origin and limits', \emph{The Journal of Supercritical Fluids} \strong{129}, pp. 3-8, DOI: \url{https://doi.org/10.1016/j.supflu.2017.02.014}.
#'
#' @export
#' @keywords internal
#'
#' @seealso \code{\link{bicmod}}, \code{\link{show_pars}}
fer_cmp_cu <- function(r, ksas, xu, x, kf, ys, porosity, qaver, gam, a0, Ng) {
  cu <- xu / (1 + xu)
  N <- Ng / 1000
  Nmg <- (1 - cu) * Ng
  Nm <- Nmg / 1000
  y <- fer_cmp_eq(r, ksas, x, kf, xu, ys, porosity, qaver, gam, Nm, a0) * Nm / N
  return(y)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION G: Relative amount of expended solvent considering only the CER and DC
# Computation of the relative amount of passed solvent at the end of the first extraction period of the complete model
# when only the first and the third periods are considered:
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Equation: Relative amount of expended solvent considering only the CER and DC of the complete BIC model
#'
#' @description Part of the \code{\link{bicmod}} workflow. \strong{This function manual is hidden from the Index.}
#'
#' @param x A \code{numeric} vector of relative amounts of expended solvent (\eqn{q}; kg/kg insoluble solid) to evaluate.
#' @param ys Extract solubility in CO2 (\eqn{y_s}; g/g).
#' @param thetae  External material (mass) transport resistance \eqn{\theta_e}.
#' @param xu Weight fraction (concentration) in the untreated solid \eqn{x_u}.
#' @param betam Coefficient that simplifies the form of the equation (\eqn{\beta}; see \strong{Eq. 3.26 in Rizza (2014)} for definition).
#' @param r Grinding efficiency \eqn{r} (fraction of broken cells).
#' @param qm Relative amount of expended solvent (\eqn{q_m}; kg/kg insoluble solid) at the end of the CER.
#' @param gam Solvent to matrix ratio in the bed (\eqn{\gamma \text{ in } kg_{solvent}/kg_{insoluble solid}}).
#' @param thetai Internal material (mass) transfer resistance \eqn{\theta_i}.
#'
#' @return The single \code{numeric} result of the evaluated equation - specifically, the relative amount of expended solvent
#' \eqn{q} (kg/kg insoluble solid).
#'
#' @details
#' The equation used to calculate the relative amount of expended solvent \eqn{q_{cmp}} considering only the Constant Extraction Rate (CER) and
#' Diffusion-Controlled (DC) periods of the overall extraction curve is (Rizza, 2014):
#'
#' \deqn{q_{cmp} = x_u \times [1 - \beta \times \ln{\{1 + (1 - r) \times [\exp{(1/\beta)}-1] \times \exp{(-\frac{q - q_m}{\gamma \times \theta_i})}\}}] - q \times y_s \times (1 - \exp{(-1/\theta_e)})}
#'
#' This is a combination of \strong{Eqs. 3.27} and \strong{3.29} as presented by Rizza (2014) (the CER and DC branches
#' of Sovova 2005, Eq. 58); the 2-region variant is not part of Sovova (1994, 2005). The DC term is evaluated in the
#' overflow-free form used by \code{\link{fer_cmp_eq}}.
#'
#' @references
#' Rizza, C.S. (2014), \emph{Experiments and Modeling of Supercritical CO2 Extraction of Lipids from Microalgae}, MSc thesis, Universita Degli Studi Di Padova, Dipartimento Di Ingegneria Industriale.
#'
#' Sovova, H. (2005), 'Mathematical model for supercritical fluid extraction of natural products and extraction curve evaluation', \emph{The Journal of Supercritical Fluids} \strong{33} (1), pp. 35-52, DOI: \url{https://doi.org/10.1016/j.supflu.2004.03.005}.
#'
#' Sovova, H. (2017), 'Broken-and-intact cell model for supercritical fluid extraction: Its origin and limits', \emph{The Journal of Supercritical Fluids} \strong{129}, pp. 3-8, DOI: \url{https://doi.org/10.1016/j.supflu.2017.02.014}.
#'
#' @export
#' @keywords internal
#'
#' @seealso \code{\link{bicmod}}, \code{\link{show_pars}}
solv_cmp <- function(x, ys, thetae, xu, betam, r, qm, gam, thetai) {
  qcmp <- .bic_dc((x - qm) / (gam * thetai), r, betam, xu) + x * ys * expm1(-1 / thetae)
  return(qcmp)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION H: Derive the SIMPLIFIED BIC MODEL (Rizza, 2014)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Build a simplified BIC model
#'
#' @description Derives, summarises, and visualises the results of the simplified Broken-and-Intact Cells (BIC) model of Sovova (2005).
#' Part of the \code{\link{bicmod}} workflow.
#'
#' @param yield A \code{numeric} vector of yields (\eqn{e}; g/g insoluble solid).
#' @param q A \code{numeric} vector of relative amount of expended solvent (\eqn{q}; kg/kg insoluble solid).
#' @param n Period corresponding to the end of the CER (\eqn{n}; in \strong{number of experimental points}).
#' @param xu Weight fraction (concentration) in the untreated solid \eqn{x_u}. Defaults to \code{NA}.
#' Must be provided only when \code{est_cu} is \code{FALSE}.
#' @param qaver Average solvent flow rate (\eqn{\dot{Q}}; kg/s).
#' @param Nm Mass of insoluble material (\eqn{N_m}; \strong{kg}, consistent with \code{qaver} in kg/s).
#' Must be provided only when \code{est_cu} is \code{FALSE}.
#' @param porosity Bed porosity (\eqn{\varepsilon}; dimensionless).
#' @param ys Extract solubility in CO2 (\eqn{y_s}; g/g). May be estimated using \code{\link{oec_bp}}. Defaults to \code{NA}.
#' Must be provided only when \code{est_cu} is \code{FALSE}.
#' @param c3 An initial estimate of the asymptotic extraction yield at infinite time (\eqn{c_u}; fraction) to be provided
#' \strong{only} when \code{est_cu} is \code{TRUE}.
#' @param Ng Total dry mass \eqn{N} (solute + insoluble material; g). Defaults to \code{NA}. Must be provided when \code{est_cu} is \code{TRUE}.
#' @param est_cu A \code{logical} indicating whether solute content in the untreated solid (kg/kg), i.e. maximum possible yield,
#' should be estimated (\code{FALSE} by default).
#' @param maxq Maximum x-axis value (solvent expended, kg/kg insoluble solid) to use for model predictions.
#' Defaults to 120% of the maximum \code{q} value.
#' @param r0  Initial estimate of the grinding efficiency \eqn{r} (fraction of broken cells).
#' @param ksas0 Initial estimate(s) of the product of the solid phase mass transfer coefficient \eqn{k_s} (m/s)
#' and the specific area between intact and broken cells \eqn{a_s} (1/m), in 1/s.
#' Can be a single value or a \code{numeric} vector for multi-start optimization (max 6 values recommended).
#' In the simplified model each value only widens the search range of \eqn{C_2}.
#' @param qc0 Initial estimate of solvent expended at the end of the CER (\eqn{q_m}; kg/kg CO2).
#' @param modpts A single \code{numeric} value specifying how many points should be modelled throughout the OEC curve range (\code{100} by default).
#' @param nlsm A \code{character} vector of non-linear optimization methods to use for convergence of the model.
#' One or more of: \code{"MM"}, \code{"tau"}, \code{"CM"}, and/or \code{"mtl"} (\strong{see \code{\link[robustbase]{nlrob}} for details}).
#' @param aggreg A string specifying how the "best" results of non-linear optimization (\code{nlsm}) should be chosen.
#' One of \code{"aard"} (default; value with minimum Average Absolute Relative Deviation is chosen) or \code{"mean"}
#' (the arithmetic mean of the results that fit, i.e. of those whose AARD is at most max(2 x AARD_min, AARD_min + 1 %);
#' degenerate candidates returned by the robust estimators are excluded).
#' @param const_flow A \code{logical} specifying whether the flow rate is constant throughout the extraction.
#' If set to \code{TRUE}, the solvent-material ratio (S/M) is \strong{not} converted to extraction time (min).
#'
#' @return A named \code{list} containing the following elements:
#' \enumerate{
#' \item \strong{$ordt}: A \code{data.frame} containing the original input data including the temporal variable \code{$t},
#' the Solvent-Solute (S/M) ratio \code{$x}, the \strong{actual} fractional yield (\code{$y}; g/g insoluble solid), as well as
#' the \strong{modeled} yield (\code{$mod_y}).
#' \item \strong{$mdt}: A \code{data.frame} of modeled data including the model type (\code{$model}),
#' the region of the extraction curve (\code{$period}), as well as S/M ratio \code{$x}, fractional yield \code{$y}, and time (\code{$t})
#' up to \code{maxq}.
#' \item \strong{$mod_pars}: The model parameters including the constants \eqn{C_1} and \eqn{C_2} (\code{"c1"} and \code{"c2"}),
#' the relative amount of expended solvent (kg/kg insoluble solid) at the end of the CER (\eqn{q_m}; \code{"qm"}),
#' the grinding efficiency (\eqn{r}; \code{"r"}), the product of the solid phase mass transfer coefficient \eqn{k_s}
#' and the specific area between intact and broken cells \eqn{a_s} (\eqn{k_sa_s}; \code{"ksas"}; 1/s), and the initial
#' fraction of solute in broken cells (\eqn{G}; \code{"G"}).
#' See \code{\link{show_pars}} for detailed description of these parameters.
#' \item \strong{$fit_pars}: A \code{character} vector of which parameters in \code{$mod_pars} were iteratively fit to the model.
#' \item \strong{$resid}: A named \code{numeric} vector of various error values for the model, including Average Absolute Relative Deviation
#' AARD (\code{"aard"}), root-mean-square error RMSE (\code{"rmse"}), and the R2 value (\code{"r2"}), over the points after the CER (\eqn{n} to \eqn{m}).
#' }
#' @export
#'
#' @details
#' The simplified model follows Sovova (2005, \strong{Eqs. 55-57}): a straight line of slope \eqn{y_s} through the
#' origin (Eq. 55) and \eqn{e = x_u[1 - C_1\exp(-C_2q)]} for \eqn{q > q_c} (Eq. 56). As in Sovova (2005, p. 47), Eq. 56 is
#' fitted only to the second part of the curve, i.e. to points \eqn{n} to \eqn{m} (at least 3 points are required);
#' \eqn{q_c} (\code{"qm"}) is the crossing point of the two parts, \eqn{r = 1 - C_1\exp(-C_2q_c/2)} and
#' \eqn{k_sa_s = (1-r)(1-\varepsilon)\dot{Q}C_2/N_m} (Eq. 57). The modelled yields in \code{$ordt} use Eq. 55 for
#' \eqn{q \le q_c} and Eq. 56 above it. (Rizza's 2014 MATLAB listing fitted Eq. 56 to all points, CER included,
#' contrary to her Eq. 3.19; this biased \eqn{C_1}, \eqn{C_2} and hence \eqn{r} and \eqn{k_sa_s}.)
#' With \code{est_cu = TRUE}, Eq. 56 with \eqn{c_u} as a third parameter is likewise fitted to points \eqn{n} to \eqn{m}.
#'
#' @references
#' Rizza, C.S. (2014), \emph{Experiments and Modeling of Supercritical CO2 Extraction of Lipids from Microalgae}, MSc thesis, Universita Degli Studi Di Padova, Dipartimento Di Ingegneria Industriale.
#'
#' Sovova, H. (2005), 'Mathematical model for supercritical fluid extraction of natural products and extraction curve evaluation', \emph{The Journal of Supercritical Fluids} \strong{33} (1), pp. 35-52, DOI: \url{https://doi.org/10.1016/j.supflu.2004.03.005}.
#'
#' Sovova, H. (2017), 'Broken-and-intact cell model for supercritical fluid extraction: Its origin and limits', \emph{The Journal of Supercritical Fluids} \strong{129}, pp. 3-8, DOI: \url{https://doi.org/10.1016/j.supflu.2017.02.014}.
#'
#' @seealso \code{\link{bicmod}}, \code{\link{show_pars}}, \code{\link{oec_bp}}, \code{\link{moderr}}
#'
#' @importFrom stats as.formula coef uniroot
bic_sm <- function(yield, q, n, xu = NA, qaver, Nm = NA, porosity, ys = NA, c3 = NA, Ng = NA, est_cu = FALSE,
                   maxq = kin_axlim(q), r0 = 0.4, ksas0 = 0.0001, qc0 = 400, aggreg = "aard", modpts = 100,
                   nlsm = c("MM","tau","CM","mtl"), const_flow = TRUE) {

  #Preliminary checks
  modnms <- c("MM","tau","CM","mtl")
  if(any(nlsm %in% "all")) nlsm <- modnms
  if(!all(nlsm %in% modnms)) stop(paste0("At least one NLS fitting method not recognised! Possible values are: ", paste0("'", modnms, "'", collapse = ", "), "."))
  if(est_cu & any(is.na(c(c3,Ng)))) stop("When 'cu' parameter estimation is required ('est_cu' set to TRUE), parameters 'c3' and 'Ng' must be provided!")
  if(!est_cu & any(is.na(c(xu,Nm,ys)))) stop("Unless 'cu' parameter estimation is required ('est_cu' set to TRUE), parameters 'xu', 'Nm', 'ys' must all be provided!")
  m <- length(q) #Number of experimental data points

  #SIMPLIFIED MODEL
  #Adjustable parameters of the simplified model:
  #r_new = first estimation of the grinding efficiency
  #ksas_new = first estimation of the product ks*as (ks = internal mass transfer coefficient ,
  #as = specific area between the regions of broken and intact cells)

  #nlrob() approach - supports multi-start when ksas0 is a vector
  #Eq. 56 of Sovova (2005) holds for q > q_c only and is fitted to the second part of the curve (points n..m; Sovova
  #2005, p. 47: "a straight line of slope ys to the first part ... and a curve described by Eq. (56) to the second
  #part"). Fitting it to all points (as Rizza's MATLAB listing did) biases C1/C2 and hence r, ksas, qm and G.
  fer_idx <- seq.int(n, m)
  npar <- if(est_cu) 3 else 2
  if(n < 1 || n > m || length(fer_idx) <= npar) {
    stop("The simplified BIC model fits Eq. 56 of Sovova (2005) to the points after the CER (points n to m) and needs at least ",
         npar + 1, " of them; reduce 'n' (now ", n, ") or add data points (now ", m, ").")
  }
  set.seed(42)
  #The closures are inlined into the formula: robustbase::nlrob() evaluates the right-hand side with the search path as
  #enclosure (not the formula's environment), so by name they would only be found if supeRcrit is attached.
  sd_formula <- if(est_cu) eval(bquote(yield ~ .(fer_sim_cu)(c1, c2, c3, q, Ng))) else
    eval(bquote(yield ~ .(fer_sim_eq)(c1, c2, q, xu)))
  optdata <- data.frame(yield = yield[fer_idx], q = q[fer_idx], if(est_cu) rep(Ng, length(fer_idx)) else rep(xu, length(fer_idx)))
  colnames(optdata)[3] <- if(est_cu) "Ng" else "xu"

  all_aards <- c()
  all_coefs <- list()
  add_cand <- function(cfs) {
    e_opt <- if(!est_cu) fer_sim_eq(cfs[["c1"]], cfs[["c2"]], q[fer_idx], xu) else
      fer_sim_cu(cfs[["c1"]], cfs[["c2"]], cfs[["c3"]], q[fer_idx], Ng)
    aard_val <- suppressWarnings(moderr(pred = e_opt, act = yield[fer_idx])[["aard"]])
    if(is.finite(aard_val)) {
      all_aards <<- c(all_aards, aard_val)
      all_coefs[[length(all_coefs) + 1]] <<- cfs
    }
  }

  #C2 (in e = xu(1 - C1 exp(-C2 q))) is a rate per unit of q, so its plausible range is set by the data's q range
  #(C2*max(q) between 1e-3 and 1e3), not only by the ksas start value: the old ksas0/20..ksas0*20 window could
  #exclude the optimum entirely (e.g. best C2 = 0.19 with the default ksas0 = 1e-4)
  qmax_dat <- max(q[is.finite(q)], na.rm = TRUE)
  for(ks in unique(ksas0)) {
    optlims <- list(lower = c(c1 = r0/20, c2 = min(ks/20, 1e-3/qmax_dat), c3 = if(est_cu) c3/20 else NULL),
                    upper = c(c1 = r0*20, c2 = max(ks*20, 1e3/qmax_dat), c3 = if(est_cu) 1 else NULL))
    for(i in seq_along(nlsm)) {
      optres <- try(robustbase::nlrob(sd_formula,
                                      data = optdata,
                                      lower = optlims[["lower"]],
                                      upper = optlims[["upper"]], method = nlsm[i]), silent = TRUE)
      if(!inherits(optres, "try-error")) {
        cfs <- coef(optres)
        add_cand(cfs)
        #Least-squares refinement from the robust estimate (Rizza 2014 used least squares, MATLAB nlinfit): with only
        #the post-CER points the robust estimators can settle far from the optimum; the candidate with the lowest
        #AARD is kept (aggreg = "aard"), so this never worsens the fit.
        lsres <- .bic_ls_refine(sd_formula, optdata, cfs, optlims[["lower"]], optlims[["upper"]])
        if(!is.null(lsres)) add_cand(lsres)
      }
    }
  }

  # Check if all optimizations failed
  if(length(all_aards) == 0) {
    warning("All optimization methods failed in the simplified model. Check input data and parameters.")
    return(NULL)
  }

  #aggreg = "mean": average only the candidates that fit (the robust estimators on the few post-CER points can return
  #degenerate solutions that would dominate the mean)
  if(aggreg == "mean") {
    keep <- all_aards <= max(2 * min(all_aards), min(all_aards) + 1)
    all_coefs <- all_coefs[keep]; all_aards <- all_aards[keep]
  }
  if(aggreg == "aard" && length(all_aards) > 0) {
    best_idx <- which.min(all_aards)
    c1 <- all_coefs[[best_idx]][["c1"]]
    c2 <- all_coefs[[best_idx]][["c2"]]
  } else {
    c1 <- mean(sapply(all_coefs, function(x) x[["c1"]]), na.rm = TRUE)
    c2 <- mean(sapply(all_coefs, function(x) x[["c2"]]), na.rm = TRUE)
  }

  if(est_cu) {
    best_idx <- which.min(all_aards)
    c3 <- if(aggreg == "aard") all_coefs[[best_idx]][["c3"]] else mean(sapply(all_coefs, function(x) x[["c3"]]), na.rm = TRUE)
    cu_est <- c3 / (1 + c3)
    return(list(cu = cu_est, mod_coefs = c(c1 = c1, c2 = c2, c3 = c3)))
  }

  #Fitting for c(1) and c(2)
  qm <- tryCatch(
    uniroot(solv_sim, interval = c(qc0/20, qc0*20), extendInt = "yes", tol = 1e-10, maxiter = 1000, xu = xu, c1 = c1, c2 = c2, ys = ys)[["root"]],
    error = function(e) {
      # Fallback: minimize |solv_sim(x)|^2 via optimize
      opt_res <- optimize(function(x) solv_sim(x, xu = xu, c1 = c1, c2 = c2, ys = ys)^2,
                          interval = c(1e-8, qc0 * 200))
      opt_res$minimum
    }
  )

  #Creation of the vector of the horizontal axis
  xdt_cer <- seq(0, qm, length.out = modpts)
  xdt_fer <- seq(qm + 0.1, maxq, length.out = modpts)

  #Calculation of the yield at each q of the horizontal axis
  ydt_cer <- xdt_cer * ys # [g/g] calculated yield of the CER
  ydt_fer <- fer_sim_eq(c1, c2, xdt_fer, xu) # [g/g] calculated yield of the FER

  #Calculation of model predictions for input data points: Eq. 55 up to the fitted crossing point qm, Eq. 56 after it
  mod_y <- ifelse(q <= qm, q * ys, fer_sim_eq(c1, c2, q, xu)) #[g/g] calculated yield (CER line, then FER curve)

  #Calculation of the first estimation of r and ksas from the simplified model
  r_new <- 1 - c1 * exp(-c2 * qm / 2) # [-] first estimation of r (Sovova 2005, Eq. 57)
  ksas_new <- (1 - r_new) * (1 - porosity) * (qaver) * c2 / Nm # [1/s] first estimation of ks*as (Eq. 57; Nm in kg)

  #Calculation of G with the simplified model
  eqc <- qm * ys
  G <- unname(eqc / xu)

  #Calculation of the residual function of the SIMPLIFIED MODEL (the fitted points n..m)
  y_fer <- yield[fer_idx] # [g/g] experimental yield of the FER
  q_fer <- q[fer_idx]
  e_fer <- fer_sim_eq(c1, c2, q_fer, xu)
  resid <- moderr(pred = e_fer, act = y_fer)

  #Compile output data
  cer_dt <- cbind.data.frame(model = rep("sim",length(xdt_cer)), period = rep("cer",length(xdt_cer)), x = xdt_cer, y = ydt_cer)
  fer_dt <- cbind.data.frame(model = rep("sim",length(xdt_fer)), period = rep("fer", length(xdt_fer)), x = xdt_fer, y = ydt_fer)
  mod_dt <- rbind.data.frame(cer_dt, fer_dt)

  if(const_flow){
    #Add time equivalent (for plotting)
    mod_dt[,"t"] <- mod_dt[,"x"]*Nm/qaver/60 #Extraction time (min)

    #Also derive time for original q data
    ort <- q*Nm/qaver/60

    ordt <- data.frame(t = ort, x = q, y = yield, mod_y = unname(mod_y))
  } else ordt <- data.frame(x = q, y = yield, mod_y = unname(mod_y))

  return(list(ordt = ordt,
              mdt = mod_dt,
              mod_pars = c(c1 = c1, c2 = c2, qm = qm, r = r_new, ksas = ksas_new, G = G),
              fit_pars = c("c1", "c2", "qm"), resid = resid))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION I: Derive the SIMPLIFIED MODEL BASED ON CHARACTERISTIC TIMES (Rizza, 2014)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Derive the simplified BIC model based on characteristic times
#'
#' @description Derives, summarises, and visualises the results of the characteristic times Broken-and-Intact Cells (BIC)
#' model of Sovova (2012, Eq. 16: plug flow, solubility-type).
#' Part of the \code{\link{bicmod}} workflow.
#'
#' @param yield Fractional yield of extract (g/g total dry solid).
#' @param t A \code{numeric} vector of times at which \code{yield} was recorded (min).
#' @param n Period corresponding to the end of the CER (in \strong{number of experimental points}).
#' @param qaver Average solvent flow rate (kg/s).
#' @param cu Solute content in the untreated solid (kg/kg), i.e. maximum possible yield as a \strong{fraction}.
#' @param N Total dry mass (\strong{kg}).
#' @param Nm Mass of insoluble material (kg; not used by this model).
#' @param ys Extract solubility in CO2 (g/g).
#' @param modpts A single \code{numeric} value specifying how many points should be modelled throughout the OEC curve range (\code{100} by default).
#' @param thetaf0 Initial estimate of the external mass transfer resistance. Defaults to \code{1}.
#' @param ti0 Initial estimate of the characteristic time of the solid phase mass transfer (min). Defaults to \code{30} min.
#' @param maxt  Maximum x-axis value (time, min) to use for model predictions.
#' Defaults to 120% of the maximum \code{t} value.
#'
#' @return A named \code{list} containing the following elements:
#' \enumerate{
#' \item \strong{$ordt}: A \code{data.frame} containing the original input data including the time variable \code{$x},
#' the \strong{actual} fractional yield (\code{$y}; g/g \strong{total dry solid}), as well as the \strong{modeled} yield (\code{$mod_y}.
#' \item \strong{$mdt}: A \code{data.frame} of modeled data including the model type (\code{$model}),
#' the region of the extraction curve (\code{$period}), as well as the time (\code{$t}) up to \code{maxt} and fractional yield \code{$y}.
#' \item \strong{$mod_pars}: The model parameters including the external mass transfer resistance (\eqn{\theta_e}; \code{"thetaf"}),
#' extraction time/duration of the FER (\eqn{t_i}; \code{"ti"}), extraction time (\eqn{t'}) and yield (\eqn{e'}; g/g total dry solid)
#' at the end of CER (\code{"tprime"} and \code{"eprime"}), and the initial fraction of solute in broken cells (\eqn{G}; \code{"G"}).
#' See \code{\link{show_pars}} for detailed description of these parameters.
#' \item \strong{$fit_pars}: A \code{character} vector of which parameters in \code{$mod_pars} were iteratively fit to the model.
#' \item \strong{$resid}: A named \code{numeric} vector of various error values for the model, including Average Absolute Relative Deviation
#' AARD (\code{"aard"}), root-mean-square error RMSE (\code{"rmse"}), and the R2 value (\code{"r2"}).
#' }
#' @export
#'
#' @details
#' The model is Eq. 16 of Sovova (2012) (plug flow, solubility-type solute): \eqn{e' = y_sq't[1 - \exp(-1/\theta_f)]}
#' up to \eqn{t_1} and \eqn{e' = c_u[1 - (1-G)\exp(-(t - t_1)/t_i)]} after it, with
#' \eqn{t_1 = Gc_u/(y_s[1 - \exp(-1/\theta_f)]q')}. \eqn{\theta_f} is fitted to points 2 to \eqn{n}; \eqn{G} and
#' \eqn{t_i} are then fitted to points \eqn{n} to \eqn{m} with \eqn{t_1} (\code{"tprime"}) tied to \eqn{G} as above, so
#' that the fitted and the reported curves are the same. For a detailed description of the other variants of the
#' Broken and Intact Cells (BIC) model, refer to \code{\link{bicmod}}.
#'
#' @references
#' Rizza, C.S. (2014), \emph{Experiments and Modeling of Supercritical CO2 Extraction of Lipids from Microalgae}, MSc thesis, Universita Degli Studi Di Padova, Dipartimento Di Ingegneria Industriale.
#'
#' Sovova, H. (2005), 'Mathematical model for supercritical fluid extraction of natural products and extraction curve evaluation', \emph{The Journal of Supercritical Fluids} \strong{33} (1), pp. 35-52, DOI: \url{https://doi.org/10.1016/j.supflu.2004.03.005}.
#'
#' Sovova, H. (2012), 'Steps of supercritical fluid extraction of natural products and their characteristic times', \emph{The Journal of Supercritical Fluids} \strong{66}, pp. 73-79, DOI: \url{https://doi.org/10.1016/j.supflu.2011.11.004}.
#'
#' Sovova, H. (2017), 'Broken-and-intact cell model for supercritical fluid extraction: Its origin and limits', \emph{The Journal of Supercritical Fluids} \strong{129}, pp. 3-8, DOI: \url{https://doi.org/10.1016/j.supflu.2017.02.014}.
#'
#' @seealso \code{\link{bicmod}}, \code{\link{show_pars}}, \code{\link{moderr}}
#'
#' @importFrom stats setNames optimize
bic_ct <- function(yield, t, n, qaver, cu, N, Nm, ys, modpts = 100, thetaf0 = 1, ti0 = 30, maxt = kin_axlim(t)) {

  #SIMPLIFIED MODEL BASED ON CHARACTERISTIC TIMES
  #Adjustable parameters of the model based on characteristic times:
  #G = initial fraction of extract in open cells
  #thetaf = external mass transfer resistance
  #ti = characteristic time of the internal mass transfer
  #eprime = yield at the end of the CER
  #tprime = time at the end of the CER
  m <- length(t)

  t1 <- t[2:n] #[min] time of the CER
  t2 <- t[n:m] #[min] time of the second extraction period
  qspec <- qaver/N*60 #[1/min] specific flow rate (kg CO2/(kg solid min))

  #First extraction period (CER)
  by1 <- yield[2:n] #[g/g] experimental yield of the CER
  #by1 <- y1 * Nm / N #[g/g] experimental yield of the CER
  #unires1 <- suppressWarnings(pracma::newtonRaphson(cer_ct_err, x0 = thetaf0, maxiter = 5000, tol = 1e-10, t1 = t1, y1 = by1, ys = ys, qspec = qspec)[["root"]])
  #unires2 <- pracma::halley(cer_ct_err, x0 = thetaf0, maxiter = 5000, tol = 1e-10, t1 = t1, y1 = by1, ys = ys, qspec = qspec)[["root"]]
  unires <- optimize(cer_ct_err, interval = c(thetaf0/100, thetaf0*100), tol = 1e-10, t1 = t1, y1 = by1, ys = ys, qspec = qspec) #FIND A WAY TO INCORPOPATE INITIAL ESTIMATE!
  thetaf <- unires[["minimum"]]
  res_tm1 <- unires[["objective"]]

  #Second extraction period (FER)
  #Sovova (2012, Eq. 16): the CER ends where the CER line reaches e' = G*cu, i.e. t1 = G*cu/(ys*(1-exp(-1/thetaf))*q').
  #t1 is therefore tied to G (and thetaf) in the fit as well as in the predictions; points before t1 lie on the CER line.
  #(Rizza's 2014 code fixed t1 at the observed t[n] in the fit but used the model t1 in the predictions.)
  by2 <- yield[n:m] #[g/g] experimental yield of the FER
  #by2 <- y2 * Nm / N #[g/g] experimental yield of the FER
  #Start values: the default (ti0, G = 0.1), data-driven ones (G from the last CER point; ti from the slope of
  #ln(1 - e'/cu) against t over the FER points, in which co-ordinates Eq. 16 is linear in t), and the best points of a
  #coarse (G, ti) grid. With t1 tied to G the objective has kinks where a data point changes branch (local minima), and
  #a start whose t1 lies beyond all data has a flat objective, so several starts are needed.
  G_dat <- min(max(by1[length(by1)] / cu, 0.01), 0.99) #G implied by the last CER point
  ti_dat <- ti0
  lfer <- suppressWarnings(log(1 - by2 / cu))
  if (sum(is.finite(lfer)) >= 2) {
    sl <- stats::coef(stats::lm(lfer ~ t2, subset = is.finite(lfer)))[[2]]
    if (is.finite(sl) && sl < 0) ti_dat <- -1 / sl
  }
  grid <- expand.grid(G = seq(0.02, 0.98, by = 0.02), ti = ti_dat * 2^seq(-4, 4, by = 0.5))
  gerr <- mapply(function(G, ti) fer_ct_err(c(ti, G), t2, by2, cu, t1, ys, qspec, thetaf), grid$G, grid$ti)
  gbest <- grid[order(gerr)[1:3], , drop = FALSE]
  starts <- c(list(c(ti0, 0.1), c(ti0, G_dat), c(ti_dat, G_dat)), lapply(seq_len(nrow(gbest)), function(i) c(gbest$ti[i], gbest$G[i])))
  ink <- NULL
  for (zeta0 in unique(starts)) { #initial values of ti and G
    cur <- try(pracma::fminsearch(fer_ct_err, zeta0, maxiter = 1000, tol = 1e-10, t1 = t1, t2 = t2, y2 = by2, cu = cu,
                                  ys = ys, qspec = qspec, thetaf = thetaf), silent = TRUE) #[min] characteristic time of the FER
    if (!inherits(cur, "try-error") && (is.null(ink) || cur[["fmin"]] < ink[["fmin"]])) ink <- cur
  }
  if (is.null(ink)) stop("The characteristic-times BIC model could not be fitted to the points after the CER.")
  ti <- ink[["xmin"]][1] #[min] Extraction time of the FER (i.e. solid mass transfer)
  G <- ink[["xmin"]][2] #Initial fraction of solute in open (broken) cells
  res_tm2 <- ink[["fmin"]]
  eprime <- unname(G * cu) #[g/g] yield at the end of the CER
  tprime <- unname(eprime / (ys * qspec * (-expm1(-1 / thetaf)))) #[min] time at the end of the CER (Sovova 2012, Eq. 16)

  #Compile model curve data
  xdt_cer <- seq(0, tprime, length.out = modpts) #[min] time vector for the horizontal axis (CER)
  ydt_cer <- cer_ct_eq(thetaf, xdt_cer, ys, qspec) #[g/g] calculated yield (CER)
  xdt_fer <- seq(tprime + 0.1, maxt, length.out = modpts) #[min] calculated time for the horizontal axis (FER)
  ydt_fer <- fer_ct_eq(G, ti, xdt_fer, cu, tprime) #[g/g] calculated yield (FER)

  #Calculation of model predictions for input data points: CER line up to tprime, FER curve after it
  mod_y <- unname(ifelse(t <= tprime, cer_ct_eq(thetaf, t, ys, qspec), fer_ct_eq(G, ti, t, cu, tprime)))

  #Calculate errors of the SIMPLIFIED MODEL BASED ON CHARACTERISTIC TIMES
  #Whole-curve errors over every observed point (CER + FER predictions together)
  resid <- moderr(pred = mod_y, act = yield)

  #Compile output data
  cer_dt <- cbind.data.frame(model = rep("ct",length(xdt_cer)), period = rep("cer",length(xdt_cer)), x = xdt_cer, y = ydt_cer)
  fer_dt <- cbind.data.frame(model = rep("ct",length(xdt_fer)), period = rep("fer", length(xdt_fer)), x = xdt_fer, y = ydt_fer)
  mod_dt <- rbind.data.frame(cer_dt, fer_dt)

  return(list(ordt = data.frame(x = t, y = yield, mod_y = mod_y), mdt = mod_dt,
              mod_pars = c(thetaf = thetaf, ti = ti, tprime = tprime, eprime = eprime, G = G), #qspec = qspec
              fit_pars = c("ti","G","thetaf"), resid = resid))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION J: Derive the COMPLETE MODEL with 3 or 2 extraction periods (Rizza, 2014)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Derive the complete BIC model
#'
#' @description Derives, summarises, and visualises the results of the complete Broken-and-Intact Cells (BIC) model:
#' the approximate analytical solution of the Sovova (1994) model, in the notation of Sovova (2005, Eqs. 58-59; called
#' the "complete model" by Rizza, 2014, Eqs. 3.22-3.29).
#' Part of the \code{\link{bicmod}} workflow.
#'
#' @param yield A \code{numeric} vector of yields (g/g insoluble solid).
#' @param q A \code{numeric} vector of relative amounts of expended solvent (kg/kg insoluble solid).
#' @param n Period corresponding to the end of the CER (in \strong{number of experimental points}).
#' @param a0 Specific surface area per unit volume of extraction bed (1/m).
#' @param gam Solvent to matrix ratio in the bed (\eqn{kg_{solvent}/kg_{insoluble solid}}).
#' @param porosity Bed porosity (dimensionless).
#' @param qaver Average solvent flow rate (kg/s).
#' @param Nm Mass of insoluble material (\strong{kg}, consistent with \code{qaver} in kg/s).
#' @param ys Extract solubility in CO2 (g/g).
#' @param xu Weight fraction (concentration) in the untreated solid.
#' @param r0 Initial estimate of the grinding efficiency (fraction of broken cells).
#' @param ksas0 Initial estimate(s) of the complete-model solid-phase parameter \eqn{k_sa_0} (1/s; the argument name is
#' kept for backward compatibility). \code{\link{bicmod}} passes \eqn{k_sa_s/(1-r)} of the simplified model and the user
#' start values divided by \eqn{1-r} (Sovova 2005, p. 47).
#' Can be a single value or a \code{numeric} vector for multi-start optimization (max 6 values recommended).
#' @param kf0 An initial estimate of the fluid phase mass transfer coefficient (m/s). Defaults to \code{0.001}.
#' @param qc0 Initial estimate of solvent expended at the end of the CER (kg/kg CO2). Defaults to \code{400}.
#' @param modpts A single \code{numeric} value specifying how many points should be modelled throughout the OEC curve range (\code{100} by default).
#' @param maxq Maximum x-axis value (solvent expended, kg/kg insoluble solid) to use for model predictions.
#' Defaults to 120% of the maximum \code{q} value.
#' @param nlsm A \code{character} vector of non-linear optimization methods to use for convergence of the model.
#' One or more of: \code{"MM"}, \code{"tau"}, \code{"CM"}, and/or \code{"mtl"} (\strong{see \code{\link[robustbase]{nlrob}} for details}).
#' @param aggreg A string specifying how the "best" results of non-linear optimization (\code{nlsm}) should be chosen.
#' One of \code{"aard"} (default; value with minimum Average Absolute Relative Deviation is chosen) or \code{"mean"}
#' (the arithmetic mean of the results that fit, i.e. of those whose AARD is at most max(2 x AARD_min, AARD_min + 1 %);
#' degenerate candidates returned by the robust estimators are excluded).
#' @param const_flow A \code{logical} specifying whether the flow rate is constant throughout the extraction.
#' If set to \code{TRUE}, the solvent-material ratio (S/M) is \strong{not} converted to extraction time (min).
#'
#' @return A named \code{list} containing the following elements:
#' \enumerate{
#' \item \strong{$ordt}: A \code{data.frame} containing the original input data including the temporal variable \code{$t},
#' the Solvent-Solute (S/M) ratio \code{$x}, the \strong{actual} fractional yield (\code{$y}; g/g insoluble solid), as well as yields
#' \strong{modeled} via the 3-period and 2-period models (\code{$y_cmp3} and \code{$y_cmp2}, respectively).
#' \item \strong{$mdt}: A \code{data.frame} of modeled data including the model type (\code{$model}),
#' the region of the extraction curve (\code{$period}), as well as S/M ratio \code{$x}, fractional yield \code{$y}, and time (\code{$t})
#' up to \code{maxq}.
#' \item \strong{$mod_pars}: The model parameters including the external mass transfer resistance (\eqn{\theta_e}; \code{"thetae"}),
#' the product of the fluid phase mass transfer coefficient \eqn{k_f} and specific surface area per unit volume of extraction bed \eqn{a_0}
#' (\eqn{k_fa_0}; \code{"kfa0"}), the relative amount of expended solvent (kg/kg insoluble solid) at the end of the CER (\eqn{q_m}; \code{"qm"}),
#' FER for the 3-period model (\eqn{q_n}; \code{"qn"}), and DC for the 2-period model (\eqn{q_{cmp}}; \code{"qs"}),
#' coefficient \eqn{\beta} (\code{"beta"}), initial fraction of solute in broken cells (\eqn{G}; \code{"G"}),
#' the fluid mass transfer coefficient (\eqn{k_f}; m/s; \code{"kf"}), grinding efficiency (\eqn{r}; \code{"r"}), the product
#' of the solid phase mass transfer coefficient \eqn{k_s} and the specific surface area \eqn{a_0}
#' (\eqn{k_sa_0}; 1/s; \code{"ksa0"}), and its equivalent \eqn{k_sa_s = k_sa_0(1-r)} (1/s; \code{"ksas_equiv"}) for
#' comparison with \code{"ksas"} of the simplified model (Sovova 2005, p. 47 and Table 3).
#' See \code{\link{show_pars}} for detailed description of these parameters.
#' \item \strong{$fit_pars}: A \code{character} vector of which parameters in \code{$mod_pars} were iteratively fit to the model.
#' \item \strong{$resid}: A named \code{numeric} vector of various error values for the model, including Average Absolute Relative Deviation
#' AARD (\code{"aard"}), root-mean-square error RMSE (\code{"rmse"}), and the R2 value (\code{"r2"}).
#' }
#' @export
#'
#' @details
#' The model is the approximate solution of the Sovova (1994) model in Sovova (2005, Eqs. 58-59; see
#' \code{\link{fer_cmp_eq}}): CER, FER and DC periods separated at \eqn{q_m} and \eqn{q_n}, with
#' \eqn{\theta_e = \varepsilon\dot{Q}/(\gamma k_fa_0N_m)} and \eqn{\theta_i = (1-\varepsilon)\dot{Q}/(\gamma k_sa_0N_m)}.
#' Its solid-phase parameter is \eqn{k_sa_0} (related to the whole particle volume), not \eqn{k_sa_s} of the simplified
#' model; \eqn{k_sa_s \approx k_sa_0(1-r)} (Sovova 2005, p. 47). It is \strong{not} the numerical "complete model" of
#' Sovova (2005) (n mixers, extraction Types A-D), which is not implemented here.
#'
#' Fitting: \eqn{k_f} is fitted to points 2 to \eqn{n} with the CER expression; \eqn{r} and \eqn{k_sa_0} are then fitted
#' to points \eqn{n} to \eqn{m} with the \strong{whole piecewise} Eq. 58 (CER, FER or DC expression according to
#' \eqn{q_m} and \eqn{q_n} of the trial parameters), as Sovova (2005, p. 48) fitted the extraction curves with Eq. 58.
#' (Rizza's 2014 MATLAB code fitted the DC expression alone to these points; that bias is removed.) The fitted, the
#' reported (\code{$ordt}) and the scored (\code{$resid}) curves are the same function. \eqn{r} is bounded to
#' \eqn{[r_0/2, \min(2r_0, 1)]} and \eqn{k_sa_0} to \eqn{[k/5, 5k]} around each start value \eqn{k}. The 2-region variant
#' (\code{"cmp2"}; CER and DC only, joined at \code{"qs"}) combines Rizza (2014) Eqs. 3.27 and 3.29 and is not part of
#' Sovova (1994, 2005).
#'
#' @references
#' Martinez, J., Martinez, J.M. (2008), 'Fitting the Sovova's supercritical fluid extraction model by means of a global
#' optimization tool', \emph{Computers & Chemical Engineering} \strong{32}, pp. 1735-1745,
#' DOI: \url{https://doi.org/10.1016/j.compchemeng.2007.08.016}.
#'
#' Rizza, C.S. (2014), \emph{Experiments and Modeling of Supercritical CO2 Extraction of Lipids from Microalgae}, MSc thesis, Universita Degli Studi Di Padova, Dipartimento Di Ingegneria Industriale.
#'
#' Sovova, H. (1994), 'Rate of the vegetable oil extraction with supercritical CO2 - I. Modelling of extraction curves',
#' \emph{Chemical Engineering Science} \strong{49} (3), pp. 409-414, DOI: \url{https://doi.org/10.1016/0009-2509(94)87012-8}.
#'
#' Sovova, H. (2005), 'Mathematical model for supercritical fluid extraction of natural products and extraction curve evaluation', \emph{The Journal of Supercritical Fluids} \strong{33} (1), pp. 35-52, DOI: \url{https://doi.org/10.1016/j.supflu.2004.03.005}.
#'
#' Sovova, H. (2017), 'Broken-and-intact cell model for supercritical fluid extraction: Its origin and limits', \emph{The Journal of Supercritical Fluids} \strong{129}, pp. 3-8, DOI: \url{https://doi.org/10.1016/j.supflu.2017.02.014}.
#'
#' @seealso \code{\link{bicmod}}, \code{\link{show_pars}}, \code{\link{moderr}}
#'
#' @importFrom stats coef setNames
bic_cmp <- function(yield, q, n, a0, gam, porosity, qaver, Nm, ys, xu, r0, ksas0, kf0 = 0.001, qc0 = 400,
                    modpts = 100, maxq = kin_axlim(q), nlsm = c("MM","tau","CM","mtl"), aggreg = "aard", const_flow = TRUE) {

  #Preliminary checks
  modnms <- c("MM","tau","CM","mtl")
  if(any(nlsm %in% "all")) nlsm <- modnms
  if(!all(nlsm %in% modnms)) stop(paste0("At least one NLS fitting method not recognised! Possible values are: ", paste0("'", modnms, "'", collapse = ", "), "."))

  #COMPLETE MODEL (approximate Sovova 1994 model = Sovova 2005, Eq. 58-59)
  #Adjustable parameters of the complete model:
  #kf = external mass transfer coefficient (m/s)
  #r = grinding efficiency
  #ksa0 = internal MT coefficient multiplied by the specific surface area a0 (1/s; Sovova 1994; NOT ks*as)
  #kf will be estimated using the equation of the CER,
  #r and ksa0 will be evaluated by fitting the whole piecewise Eq. 58 (CER/FER/DC by qm, qn) to points n..m.
  #r and ksas/(1-r) of the simplified model are used as initial values of the second fitting.
  if (!is.finite(r0) || r0 <= 0 || r0 >= 1) r0 <- 0.5
  #First extraction period
  m <- length(yield)
  q1 <- q[2:n]
  y1 <- yield[2:n]

  #APPROACHES FOR UNIVARIATE ROOT FINDING
  #kf is fitted by MINIMISING the CER error over log(kf) (a root search on the always-positive AARD, used before,
  #simply stopped near the start value). Deterministic and independent of kf0: a log-grid over the physically
  #plausible range 1e-8..1 m/s, then a local refinement. When the error surface is flat (kf too large to matter:
  #external resistance negligible), the grid minimiser is kept (best fit, still deterministic) and a warning gives
  #the smallest kf that reaches the minimum error, i.e. the value above which kf is not determined.
  kf_err <- function(lk) { e <- cer_cmp_err(exp(lk), q1 = q1, y1 = y1, a0 = a0, gam = gam, porosity = porosity,
                                             qaver = qaver, Nm = Nm, ys = ys); if (is.finite(e)) e else 1e10 }
  lgrid <- seq(log(1e-8), log(1), length.out = 161)
  egrid <- vapply(lgrid, kf_err, numeric(1))
  emin <- min(egrid)
  ok <- which(egrid <= emin + 0.02)
  ib <- which.min(egrid)
  flat <- length(ok) > 10 || ib == length(lgrid)              # a wide plateau, or the minimum at the upper edge
  if (flat) {
    kf <- exp(lgrid[ib])
    warning("The fluid-phase mass-transfer coefficient kf is not determined by the constant-rate data (the fit is ",
            "insensitive to kf above ", signif(exp(lgrid[min(ok)]), 3), " m/s, i.e. external mass-transfer resistance ",
            "is negligible); the reported kf is only indicative.", call. = FALSE)
  } else {
    lo <- lgrid[max(1, ib - 1)]; hi <- lgrid[min(length(lgrid), ib + 1)]
    kf <- exp(stats::optimize(kf_err, interval = c(lo, hi), tol = 1e-9)[["minimum"]])
  }
  #kf2 <- pracma::halley(cer_cmp_err, x0 = iota0, maxiter = 5000, tol = 1e-08, q1 = q1, y1 = y1, a0 = a0, gam = gam, porosity = porosity, qaver = qaver, Nm = Nm, ys = ys)[["root"]]
  #kf <- mean(c(kf1,kf2), na.rm = TRUE) #[1/s] external MT coefficient
  kfa0 <- kf * a0

  #Second and third extraction period
  q2 <- q[n:m]
  y2 <- yield[n:m]

  # Support multi-start: ksas0 (start values of ksa0) can be a vector
  ksa0_vals <- unique(c(ksas0))
  ksa0_vals <- ksa0_vals[is.finite(ksa0_vals) & ksa0_vals > 0]
  if (!length(ksa0_vals)) ksa0_vals <- 1e-4
  cmp_optdata <- data.frame(y2 = y2, q2 = q2,
                             kf = rep(kf, length(q2)),
                             xu = rep(xu, length(q2)),
                             ys = rep(ys, length(q2)),
                             porosity = rep(porosity, length(q2)),
                             qaver = rep(qaver, length(q2)),
                             gam = rep(gam, length(q2)),
                             Nm = rep(Nm, length(q2)),
                             a0 = rep(a0, length(q2)))

  set.seed(42)
  all_aards <- c()
  all_coefs <- list()

  #Objective: the whole piecewise Eq. 58 (CER/FER/DC by the trial qm, qn), as Sovova (2005, p. 48) fitted extraction
  #curves with Eq. 58. Rizza's (2014) code fitted only the DC expression to these points, which is not valid for points
  #before qn (in the bundled example, point n lies in the FER period) and biased r by about -10 %.
  add_cand <- function(cfs) {
    optpred <- cmp3_eq(cfs[["r"]], cfs[["ksa0"]], q2, kf, xu, ys, porosity, qaver, gam, Nm, a0)
    aard_val <- suppressWarnings(moderr(pred = optpred, act = y2, m = length(y2))[["aard"]])
    if(is.finite(aard_val)) {
      all_aards <<- c(all_aards, aard_val)
      all_coefs[[length(all_coefs) + 1]] <<- cfs
    }
  }
  #The closure is inlined into the formula: robustbase::nlrob() evaluates the right-hand side with the search path as
  #enclosure (not the formula's environment), where the internal cmp3_eq() is not visible.
  cmp_formula <- eval(bquote(y2 ~ .(cmp3_eq)(r, ksa0, q2, kf, xu, ys, porosity, qaver, gam, Nm, a0)))
  for(ks in ksa0_vals) {
    lims <- list(lower = c(r = r0/2, ksa0 = ks/5), upper = c(r = min(r0*2, 1), ksa0 = ks*5))
    for(i in seq_along(nlsm)) {
      optres <- suppressWarnings(try(robustbase::nlrob(
        cmp_formula,
        data = cmp_optdata,
        lower = lims[["lower"]],
        upper = lims[["upper"]],
        method = nlsm[i]), silent = TRUE))
      if(!inherits(optres, "try-error")) {
        cfs <- coef(optres)
        add_cand(cfs)
        #Least-squares refinement (as in Rizza's nlinfit / Sovova's fits); kept only if its AARD is lower (aggreg = "aard")
        lsres <- .bic_ls_refine(cmp_formula, cmp_optdata, cfs, lims[["lower"]], lims[["upper"]])
        if(!is.null(lsres)) add_cand(lsres)
      }
    }
  }

  # Check if all optimizations failed
  if(length(all_aards) == 0) {
    warning("All optimization methods failed in the complete model. Check input data and parameters.")
    return(NULL)
  }

  #aggreg = "mean": average only the candidates that fit (the robust estimators on the few post-CER points can return
  #degenerate solutions that would dominate the mean)
  if(aggreg == "mean") {
    keep <- all_aards <= max(2 * min(all_aards), min(all_aards) + 1)
    all_coefs <- all_coefs[keep]; all_aards <- all_aards[keep]
  }
  if(aggreg=="aard") {
    best_idx <- which.min(all_aards)
    r <- all_coefs[[best_idx]][["r"]]
    ksa0 <- all_coefs[[best_idx]][["ksa0"]]
  } else if(aggreg == "mean") {
    r <- mean(sapply(all_coefs, function(x) x[["r"]]), na.rm = TRUE)
    ksa0 <- mean(sapply(all_coefs, function(x) x[["ksa0"]]), na.rm = TRUE)
  }
  ksas <- ksa0 #name used by fer_cmp_eq()/solv_cmp() below (ks*a0, see ?fer_cmp_eq)

  cmperr <- fer_cmp_eq(r, ksas, q2, kf, xu, ys, porosity, qaver, gam, Nm, a0, out = "all")
  qm <- cmperr[["pars"]][["qm"]] #q at the end of the CER
  thetai <- cmperr[["pars"]][["thetai"]] #[-] internal mass transfer resistance
  thetae <- (porosity * qaver) / (gam * kf * a0 * Nm) #[-] external mass transfer resistance
  betam <- cmperr[["pars"]][["betam"]] #Coefficient
  qn <- cmperr[["pars"]][["qn"]] #q at the end of the FER

  #Computation of prediction errors
  #Whole-curve errors are computed below from the per-point 3-period predictions (see 'resid')

  #Compile plot data for 3-period complete model
  #Creation of the vector of the horizontal axis
  xdt_cer <- seq(0, qm, length.out = modpts) #[kg/kg] q of the CER
  xdt_fer <- seq(qm + 0.1, qn, length.out = modpts) #[kg/kg] q of the FER
  xdt_dc <- seq(qn + 0.1, maxq, length.out = modpts) #[kg/kg] q of the DC

  #Computation of the yield at each q of the horizontal axis
  cmpres <- fer_cmp_eq(r, ksas, xdt_dc, kf, xu, ys, porosity, qaver, gam, Nm, a0, out = "all", x1 = xdt_cer, x2 = xdt_fer)
  ydt_cer <- cmpres[["y1"]] #[g/g] yield of the CER
  ydt_fer <- cmpres[["y2"]] #[g/g] yield of the FER
  ydt_dc <- cmpres[["y3"]] #[g/g] yield of the DC

  #Complete model with 2 equations (only CER and DC periods considered)
  qs <- pracma::newtonRaphson(solv_cmp, x0 = qc0, maxiter = 5000, tol = 1e-08, ys = ys, thetae = thetae, xu = xu, betam = betam, r = r, qm = qm, gam = gam, thetai = thetai)[["root"]]
  #qs <- uniroot(solv_cmp, interval = c(0, maxq), tol = 1e-8, maxiter = 1000, ys = ys, thetae = thetae, xu = xu, betam = betam, r = r, qm = qm, gam = gam, thetai = thetai)[["root"]]

  #Calculation of G with the COMPLETE MODEL
  G <- unname((qs * ys * (-expm1(-1 / thetae))) / xu)

  #Compile plot data for 2-period complete model
  xdt_cer2 <- seq(0, qs, length.out = modpts)
  xdt_dc2 <- seq(qs, maxq, length.out = modpts)
  cmpres2 <- fer_cmp_eq(r, ksas, xdt_dc2, kf, xu, ys, porosity, qaver, gam, Nm, a0, out = "all", x1 = xdt_cer2, x2 = NA)
  ydt_cer2 <- cmpres2[["y1"]]
  ydt_dc2 <- cmpres2[["y3"]]

  #Calculation of model predictions for input data points (3-period model: the fitted function itself)
  y_cmp3 <- cmp3_eq(r, ksa0, q, kf, xu, ys, porosity, qaver, gam, Nm, a0)

  #Ditto for 2-period model (CER expression up to qs, DC expression after it, as in predict_bic())
  cmpred2 <- fer_cmp_eq(r, ksas, q, kf, xu, ys, porosity, qaver, gam, Nm, a0, out = "all", x1 = q, x2 = NA)
  y_cmp2 <- unname(ifelse(q <= qs, cmpred2[["y1"]], cmpred2[["y3"]]))

  #Compile output data
  cer_dt_cmp3 <- cbind.data.frame(model = rep("cmp3", length(xdt_cer)), period = rep("cer",length(xdt_cer)), x = xdt_cer, y = ydt_cer)
  fer_dt_cmp3 <- cbind.data.frame(model = rep("cmp3", length(xdt_fer)), period = rep("fer", length(xdt_fer)), x = xdt_fer, y = ydt_fer)
  dc_dt_cmp3 <- cbind.data.frame(model = rep("cmp3", length(xdt_dc)), period = rep("dc", length(xdt_dc)), x = xdt_dc, y = ydt_dc)
  cer_dt_cmp2 <- cbind.data.frame(model = rep("cmp2", length(xdt_cer2)), period = rep("cer",length(xdt_cer2)), x = xdt_cer2, y = ydt_cer2)
  fer_dt_cmp2 <- cbind.data.frame(model = rep("cmp2", length(xdt_dc2)), period = rep("dc", length(xdt_dc2)), x = xdt_dc2, y = ydt_dc2)
  mod_dt <- do.call(rbind.data.frame, list(cer_dt_cmp3, fer_dt_cmp3, dc_dt_cmp3, cer_dt_cmp2, fer_dt_cmp2))
  colnames(mod_dt) <- colnames(cer_dt_cmp3)

  if(const_flow){
    #Add time equivalent (for plotting)
    mod_dt[,"t"] <- mod_dt[,"x"]*Nm/qaver/60 #Extraction time (min)

    #Also derive time for original q data
    ort <- q*Nm/qaver/60

    ordt <- data.frame(t = ort, x = q, y = yield, y_cmp3 = y_cmp3, y_cmp2 = y_cmp2)
  } else ordt <- data.frame(x = q, y = yield, y_cmp3 = y_cmp3, y_cmp2 = y_cmp2)

  #Whole-curve errors of the 3-period model over all observed points after the origin
  resid <- moderr(pred = ordt[["y_cmp3"]][-1], act = ordt[["y"]][-1])

  #ksa0 (Sovova 1994; 1/s) and its ks*as equivalent ksa0*(1 - r) (Sovova 2005, p. 47; Table 3) for comparison with the
  #simplified model's "ksas". (Before 2026-12 the complete model reported ksa0 under the name "ksas".)
  mod_pars <- list(thetae = thetae, kfa0 = kfa0, qm = qm, qn = qn, qs = qs, beta = betam, G = G, kf = kf, r = r,
                   ksa0 = ksa0, ksas_equiv = ksa0 * (1 - r))
  return(list(ordt = ordt,
              mdt = mod_dt,
              mod_pars = setNames(vapply(mod_pars, function(v) as.numeric(v)[1], numeric(1)), names(mod_pars)),
              fit_pars = c("kf","r","ksa0"),
              resid = resid))
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION K: Create kinetic model plots
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Create kinetic model plots
#'
#' @description Creates a plot of BIC or other kinetic model showing extraction curve points and up to three regions of the
#' modeled curve including the Constant Extraction Rate (CER), Falling Extraction Rate (FER), and the Diffusion-Controlled (DC) regions.
#' Part of the \code{\link{bicmod}} workflow.
#'
#' @param pts A \code{data.frame} of original Overall Extraction Curve (OEC) points (including both temporal and signal variables).
#' @param mod A \code{data.frame} of the model curve to plot alongside \code{pts}.
#' @param ptvars,modvars A \code{character} vector of length 2 specifying column names of the temporal and signal variables
#' in \code{pts} and \code{mod}, respectively. If \code{modvars} is not provided, it is set to be equal to \code{ptvars}.
#' @param grp An \strong{optional} named \code{character} vector of length 2 specifying column names with grouping variables
#' for \strong{model type} (\code{"mod"}) and \strong{OEC region} (\code{"reg"}).
#' @param cols Either \code{"default"} or a named \code{character} vector of plot colours for points (\code{"id"}),
#' model curve without sub-division into regions (\code{"mod"}), as well as with sub-division into CER (\code{"cer"}),
#' FER (\code{"fer"}), and DC (\code{"dc"}) regions of the extraction curve.
#' @param pltlabs An \strong{optional} named \code{character} vector of labels for the temporal (\code{"x"}) and
#' signal (\code{"y"}) variables to display in plots. Defaults to \code{ptvars}.
#' @param draw A \code{logical} switch specifying whether the generated plot(s) should be printed? Defaults to \code{FALSE}.
#'
#' @return A \code{list} of one or more plots of class \code{"ggplot"}.
#' @export
#'
#' @seealso \code{\link{bicmod}}, \code{\link{ktsmod}}, \code{\link{show_pars}}
#'
#' @import ggplot2
#'
kin_plot <- function(pts, mod, ptvars = c("x","y"), modvars = NA, grp = c(mod = "model", reg = "period"),
                     cols = "default", pltlabs = c(x = ptvars[1], y = ptvars[2]), draw = FALSE) {

  #Preliminary checks
  if(any(sapply(list(pts,mod), function(x) !is.data.frame(x)))) stop("Input data 'pts' and 'mod' must both be data frames!")
  if(any(is.na(modvars)) & is.character(ptvars)) modvars <- ptvars
  if(!all(ptvars %in% colnames(pts))|!all(modvars %in% colnames(mod))) stop("At least some of the column names provided in 'ptvars' and/or 'modvars' were not recognised!")
  if(length(ptvars)!=2|length(modvars)!=2) stop("Where provided, 'ptvars' and 'modvars' must be character vectors of length 2!")
  if(!all(names(grp) %in% c("mod","reg"))) stop("Argument 'grp' must be a named vector of grouping variables for model ('mod') and region of the extraction curve ('reg')!")
  if(!is.na(grp["reg"])) {
    if(!all(mod[,grp["reg"]] %in% c("cer","fer","dc"))) stop("When an extraction curve region grouping is provided, currently the only supported group names are: 'cer', 'fer', and 'dc'!")
  }
  if(!all(is.na(pltlabs)) & !all(names(pltlabs) %in% c("title","x","y"))) stop("The vector of custom plot labels 'pltlabs' must include one or more of the following names: 'title', 'x', or 'y'!")

  #Set up plot colours
  defcols <- c(id = "black", mod = "navy", cer = "red", fer = "blue", dc = "darkgreen")
  cols <- supp_pars(pars = cols, defpars = defcols, parlb = "cols")

  #Create plots
  if(!is.na(grp["mod"])) {
    mod <- split(mod, f = mod[,grp["mod"]])
  } else {
    mod <- list(mod)
    names(mod) <- "model"
  }

  #Make base plot of experimental data
  baseplt <- ggplot2::ggplot(data = pts, aes(x = .data[[ptvars[1]]], y = .data[[ptvars[2]]])) +
    geom_point(pch = 16, colour = cols["id"]) +
    scale_x_continuous(breaks = scales::breaks_pretty(n = 6)) +
    scale_y_continuous(breaks = scales::breaks_pretty(n = 6)) +
    theme(aspect.ratio = 1,
          panel.background = element_blank(),
          axis.text = element_text(colour = "black", size = 12),
          axis.title = element_text(colour = "black", size = 13),
          axis.line = element_line(colour = "black"),
          legend.title = element_blank(),
          #legend.key = element_rect(fill = "grey90", colour = "black"),
          legend.position.inside = c(0.93, 0.15),
          legend.text = element_text(size = 11))

  #Create output plot list
  pltlst <- list()
  for(i in seq_along(mod)) {
    #Add model curve (optionally grouped by extraction period)
    if(is.na(grp["reg"])) {
      curplt <- baseplt + geom_path(data = mod[[i]], colour = cols["mod"])
    } else {
      curplt <- baseplt + geom_path(data = mod[[i]], aes(colour = .data[[grp["reg"]]])) +
        scale_colour_manual(values=cols[c("cer","fer","dc")],
                            labels = c("cer" = "CER", "fer" = "FER", "dc" = "DC"),
                            breaks = c("cer","fer","dc"))
    }

    #Add  plot labels
    if(!all(is.na(pltlabs))) curplt <- curplt + labs(title = if("title" %in% names(pltlabs)) pltlabs["title"] else waiver(),
                                                     x = if("x" %in% names(pltlabs)) pltlabs["x"] else waiver(),
                                                     y = if("y" %in% names(pltlabs)) pltlabs["y"] else waiver())
    pltlst[[names(mod)[i]]] <- curplt
  }

  #Optionally draw the plots
  if(draw) print(pltlst)
  return(pltlst)
}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#FUNCTION: Predict response for BIC model (Sovova)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#' @title Predict response using built BIC models
#'
#' @description Predicts responses from new temporal data using BIC (Broken-and-Intact Cells) models
#' built via \code{\link{bicmod}}.
#'
#' @param input A BIC model output from \code{\link{bicmod}}.
#' @param newdata A \code{numeric} value or vector of new data (extraction time or solvent-to-insoluble solid ratio)
#' to make predictions for.
#' @param units Specifies the units of the input data (\code{newdata}). One of \code{"time"} (extraction time in minutes)
#' or the default \code{"sm"} (solvent-to-insoluble solid material ratio, dimensionless).
#' @param get_yields A \code{logical} specifying whether mass and percentage yields should be calculated from the default
#' prediction format (g/g insoluble solid, i.e. \strong{fractional yield}).
#'
#' @return A \code{list} of length 3 containing the model \code{$predictions}, a helpful \code{$unit_chart} showing the units
#' pertaining to the predictions, and a \code{$description} providing some additional details about the predictions (such as the
#' process conditions which they are valid for).
#'
#' @details
#' Complete-model (3-period) predictions evaluate the same piecewise Sovova (2005) Eq. 58 that \code{\link{bic_cmp}}
#' fits. The solid-phase parameter is read from \code{mod_pars["ksa0"]}; results of \code{\link{bicmod}} created before
#' this parameter was renamed (where the same quantity was stored as \code{"ksas"}) are still accepted.
#'
#' @export
#'
#' @seealso \code{\link{bicmod}}
predict_bic <- function(input, newdata, units = "sm", get_yields = TRUE) {

  #Preliminary checks
  modtypes <- c("sim", "ct", "cmp")
  modnms <- setNames(c("Simple", "Characteristic Times", "Complete"), modtypes)
  if(!all(c("plots", "data", "input", "call") %in% names(input)) | !any(modtypes %in% names(input))) stop("The 'input' data must originate from function 'bicmod'!")
  if(!any(c("sm","time") %in% units)) stop("The 'units' of 'newdata' must be one of 'time' or 'sm' (ratio of solvent to insoluble solid)!")

  #Retrieve input parameters
  inpr <- input[["input"]]

  #Begin processing
  finres <- preds <- list()
  for(i in which(names(input) %in% modtypes)) {
    #Get necessary data from current model
    curmod <- input[[i]]
    curnm <- names(input)[i]

    cat("\nWorking on model type: '", curnm, "' (", modnms[curnm], ")...", sep = "")

    #Determine whether time data is available
    timecol <- if(curnm=="ct") "x" else "t"
    time_chk <- any(colnames(curmod[["ordt"]]) %in% timecol)
    if(!time_chk & units == "time") {
      cat("\nNo predictions were made for this model type since no extraction time data is available! Skipping...")
      next
    } else {
      #Convert units where necessary
      data_sm <- if(units == "time") 60*newdata*inpr["flow"]/inpr["Nm"] else if(units == "sm") newdata
      data_time <- if(units == "time") newdata else if(units == "sm") newdata*inpr["Nm"]/inpr["flow"]/60
    }

    #Get modeled parameters
    modpr <- curmod[["mod_pars"]]

    #Get initial predictions
    if(curnm == "sim") {
      preds[[curnm]] <- unname(sapply(data_sm, function(x) if(modpr["qm"] < x) fer_sim_eq(modpr["c1"], modpr["c2"], x, inpr["xu"]) else x * inpr["ys"]))
    } else if(curnm == "ct") {
      if(units == "sm") {
        cat("\nNo predictions were made for the characteristic times model since input data is a solvent-material ratio (check 'units').")
        preds[[curnm]] <- rep(NA, length(data_time))
      } else {
        qspec <- inpr["flow"]/(inpr["Ng"]/1000)*60
        preds[[curnm]] <- unname(sapply(data_time, function(x) if(modpr["tprime"] < x) fer_ct_eq(modpr["G"], modpr["ti"], x, inpr["cu"], modpr["tprime"]) else cer_ct_eq(modpr["thetaf"], x, inpr["ys"], qspec)))
      }
    } else if(curnm == "cmp") {
      #Solid-phase parameter ks*a0: "ksa0" since 2026-12; objects fitted earlier stored the same quantity as "ksas"
      ksa0 <- if("ksa0" %in% names(modpr)) modpr[["ksa0"]] else modpr[["ksas"]]
      #Three-period model (the piecewise Eq. 58 that was fitted; predictions are kept in the order of 'newdata')
      preds[[paste0(curnm,"3")]] <- cmp3_eq(ksa0 = ksa0, r = modpr[["r"]], q = unname(data_sm), kf = modpr[["kf"]],
                                            xu = inpr[["xu"]], ys = inpr[["ys"]], porosity = inpr[["porosity"]],
                                            qaver = inpr[["flow"]], gam = inpr[["gamma"]], Nm = inpr[["Nm"]], a0 = inpr[["a0"]])

      #Ditto for 2-period model
      cer2 <- data_sm <= modpr["qs"]
      preds_cmp2 <- fer_cmp_eq(modpr["r"], ksa0,
                               data_sm[!cer2], modpr["kf"], inpr["xu"], inpr["ys"],
                               inpr["porosity"], inpr["flow"], inpr["gamma"], inpr["Nm"], inpr["a0"], out = "all",
                               x1 = data_sm[cer2], x2 = NA)
      out2 <- rep(NA_real_, length(data_sm))
      out2[cer2] <- preds_cmp2[["y1"]]
      out2[!cer2] <- preds_cmp2[["y3"]]
      preds[[paste0(curnm, "2")]] <- out2
    }
    curpreds <- preds[grepl(curnm, names(preds))]

    #Convert q (kg/kg insoluble solid) to S/M (kg/kg total mass loaded)
    sm <- inpr["flow"]*1000*60*data_time/inpr["mass_in"]

    #Compile results into a data.frame
    nmlist <- if(!grepl("cmp", curnm)) curnm else c("cmp2", "cmp3")
    for(j in nmlist) {
      finres[[j]] <- data.frame(t = data_time, q = data_sm, sm = sm, yield = preds[[j]])
      #Optionally decode responses, converting yield into mass AND percentage yields
      if(get_yields) {
        if(j==nmlist[1]) cat("\nConverting fractional yield into mass and percentage yield...")
        yield_mass <- (if(j=="ct") preds[[j]]*(inpr["Ng"]/1000)/inpr["Nm"] else preds[[j]])*(inpr["Nm"]*1000) #[g] Absolute yield
        yield_percent <- yield_mass/(inpr["mass_in"]*(1-inpr["moisture"]/100))*100 #[% dry weight] Relative yield
        finres[[j]] <- cbind.data.frame(finres[[j]], yield_mass = yield_mass, yield_percent = yield_percent)
      }
    }
  }

  #Create a chart of units for reference
  modnum <- length(modtypes)
  unit_chart <- data.frame(model_type = modtypes,
                           t = rep("min", modnum),
                           q = rep("kg/kg insoluble solid", modnum),
                           sm = rep("dimensionless (S/M ratio)", modnum),
                           yield = c("g/g insoluble solid", "g/g total solid", "g/g insoluble solid"),
                           yield_mass = rep("g", modnum),
                           yield_percent = rep("percent dry weight", modnum))

  unit_chart <- unit_chart[unit_chart[,"model_type"] %in% modtypes, colnames(unit_chart) %in% colnames(finres[[1]])]

  #Compile statement about parameters for which the model is valid
  parnms <- c(pres = "Pressure", temp = "Temperature", flow = "Flow rate", cu = "Extractable fraction",
              etoh = "Co-solvent concentration", D = "Extractor diameter", L = "Extractor height")
  parunits <- c(pres = "bar", temp = "C", flow = "g/min", cu = "", etoh = "percent CO2 flow",
                D = "m", L = "m")
  whichnms <- which(names(inpr) %in% names(parnms))
  statepars <- inpr[names(inpr)[whichnms]]
  finfilter <- match(names(parnms), names(statepars))
  if("flow" %in% names(statepars)) statepars["flow"] <- round(statepars["flow"]*1000*60, 2)

  statement <- paste0("\nPredictions are valid for the following process parameters:",
                      paste0("\n", parnms[finfilter], " of ", statepars[names(parnms[finfilter])],
                             " ", parunits[finfilter], ".", collapse = ""))
  statement <- append(statement, paste0("\nRefer to the unit chart for units of input and predicted data."))

  return(list(predictions = finres, unit_chart = unit_chart, description = statement))
}
