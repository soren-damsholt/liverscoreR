#' Model for End-Stage Liver Disease (MELD) score
#'
#' Calculates the Model for End-Stage Liver Disease (MELD).
#'
#' @details The MELD score is calculated from s-Creatinine, s-Bilirubin and
#'   s-inr. Creatinine is bounded between 1 and 4 \eqn{mg/dL}, while bilirubin
#'   and INR have a lower bound at 1. Both US and SI units are applicable for
#'   this function, where SI units are automatically converted to \eqn{mg/dL}
#'   before calculation. If a patient has received dialysis \eqn{\ge} 2 or
#'   \eqn{\ge 24 h} continuous veno-venous haemodialysis (CVVHD) the week prior
#'   to blood sampling, the setting dialysis should be set to `TRUE`,
#'   in which case creatinine is hardcoded to 4 (\eqn{mg/dL}).
#'   The MELD calculation follows this formula:
#' \enumerate{
#'  \deqn{MELD = 10 \times round(
#'    0.957 \times \log(Creatinine) +
#'    0.378 \times \log(Bilirubin)+
#'    1.120\times \log(INR) + 0.643, digits = 10)}}
#'
#'   If one or more of the required input values are missing for an observation,
#'   the corresponding MELD values is returned as "NA".
#'
#' @references
#' * Kamath PS, Wiesner RH, Malinchoc M, Kremers W, Therneau TM, Kosberg CL,
#' D'Amico G, Dickson ER, Kim WR. A model to predict survival in patients with
#' end-stage liver disease. Hepatology. 2001 Feb;33(2):464-70. PMID: 11172350.
#' doi: [10.1053/jhep.2001.22172](https://dx.doi.org/10.1053/jhep.2001.22172).
#' * Wiesner R, Edwards E, Freeman R, Harper A, Kim R, Kamath P, Kremers W, Lake
#' J, Howard T, Merion RM, Wolfe RA, Krom R; United Network for Organ Sharing
#' Liver Disease Severity Score Committee. Model for end-stage liver disease
#' (MELD) and allocation of donor livers. Gastroenterology. 2003
#' Jan;124(1):91-6. PMID: 12512033.
#' doi: [10.1053/gast.2003.50016](https://dx.doi.org/10.1053/gast.2003.50016).
#'
#' @seealso [meldna()], [meld3()]
#'
#' @param creatinine Serum creatinine in either mg/dL (US units) or \eqn{\mu}{u}
#' mol/L (SI units).
#' @param bilirubin Serum total bilirubin in either mg/dL (US units) or
#' \eqn{\mu}{u}mol/L (SI units).
#' @param inr International normalized ratio of coagulation factor II, VII and
#'   X.
#' @param dialysis Logical parameter setting if the patient has received CVVHD
#'   or dialysis \eqn{\ge} 2 the prior week. (default = FALSE).
#'   If set to `TRUE`, creatinine is hard-coded to 4.0 \eqn{mg/dL}
#'   before calculation.
#' @param units Parameter setting if the measurements are based on "US" units
#'   (mg/dL) or SI units (\eqn{\mu}{u} mol/L). Default value is "US". If the
#'   setting is changed to "SI", creatinine and bilirubin will be converted to
#'   mg/dL by multiplying their respective conversion factor.
#' @param creatinine_conversion_factor Factor multiplied to creatinine to
#'   convert from \eqn{\mu}{u} mol/L to mg/dL (default = 0.0113).
#' @param bilirubin_conversion_factor Factor multiplied to bilirubin to convert
#'   from \eqn{\mu}{u} mol/L to mg/dL (default = 0.0584).
#' @param digits Integer setting the number of digits the final score is rounded
#'   to (default = 0)
#'
#' @returns A numeric vector of MELD scores, rounded to the nearest integer.
#' @export
#'
#' @examples
#' # US units (mg/dL)
#' meld(creatinine = 1.2, bilirubin = 3.0, inr = 2.0,
#'      units = "US", dialysis = FALSE)
#' # 20
#'
#' # or simply:
#' meld(1.2, 3.0, 2.0)
#'
#' # If the patient has received dialysis 2 or more the week prior to sampling,
#' # we should set the `dialysis` parameter to `TRUE`. This will hard-code the
#' # creatinine value to 4.0, regardless of measured value.
#' meld(creatinine = 1.2, bilirubin = 3.0, inr = 2.0,
#'      units = "US", dialysis = TRUE)
#' # 32
#' 
#' # The `dialysis` setting works after unit conversion, and is therefore not
#' # affected by the `units` setting.
#'
#' # If you are using SI units, you need to change the `units` setting to "SI",
#' # which will then automatically convert your values before
#' # caluculating the MELD score.
#' meld(creatinine = 120, bilirubin = 80, inr = 2.0, units = "SI")
#' # 23
#' 
#' # The MELD function is fully vectorized and can be applied to your entire
#' # dataset.
#' meld(c(120, 90, 70), c(80, 60, 45), c(2, 1.8, 1.6), units = "SI")
#' # 23 18 15
meld <- function(creatinine, bilirubin, inr, dialysis = FALSE, units = "US",
                 creatinine_conversion_factor = 0.0113,
                 bilirubin_conversion_factor = 0.0584,
                 digits = 0) {
  # Input check
  .check_scalar_choice(units, c("US", "SI"), "units")
  .check_logical(dialysis, "dialysis")

  numeric_inputs <- list(
    creatinine = creatinine,
    bilirubin = bilirubin,
    inr = inr
  )
  input_lengths <- vapply(numeric_inputs, length, integer(1))

  if (any(input_lengths == 0L)) {
    stop("Input vectors must contain at least one observation")
  }
  if (length(unique(input_lengths)) != 1L) {
    stop("All patient-level input vectors must have the same length")
  }

  n <- input_lengths[1]
  .check_scalar_or_length(dialysis, n, "dialysis")

  if (length(dialysis) == 1L) {
    dialysis <- rep(dialysis, n)
  }

  # Locate missing values
  missing <- is.na(creatinine) |
    is.na(bilirubin) |
    is.na(inr)

  .warn_missing(missing)

  # Convert SI units to mg/dL
  if (units == "SI") {
    creatinine <- creatinine * creatinine_conversion_factor
    bilirubin <- bilirubin * bilirubin_conversion_factor
  }

  # If dialysis
  creatinine[dialysis] <- 4.0

  # Set MELD minimum values
  creatinine <- pmin(pmax(creatinine, 1), 4)
  bilirubin <- pmax(bilirubin, 1)
  inr <- pmax(inr, 1)


  # Calculate meld
  meld <- (0.957 * log(creatinine) +
             0.378 * log(bilirubin) +
             1.120 * log(inr) +
             0.643) * 10

  meld[missing] <- NA_real_

  round(meld, digits = digits)
}
