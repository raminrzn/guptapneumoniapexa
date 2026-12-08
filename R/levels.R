# Input levels shared by the Gupta NSQIP calculators. Codes and labels are those
# of the authors' calculators (surgicalriskcalculator.com).

.gp_procedures <- c(
  "1" = "Anorectal", "2" = "Aortic", "3" = "Bariatric", "4" = "Brain", "5" = "Breast",
  "6" = "Cardiac", "7" = "ENT (except thyroid/parathyroid)", "8" = "Foregut/Hepatopancreatobiliary",
  "9" = "Gallbladder, appendix, adrenal and spleen", "10" = "Hernia (ventral, inguinal, femoral)",
  "11" = "Intestinal", "12" = "Neck (Thyroid and Parathyroid)", "13" = "Obstetric/Gynecologic",
  "14" = "Orthopedic and non-vascular Extremity", "15" = "Other abdominal", "16" = "Peripheral Vascular",
  "17" = "Skin", "18" = "Spine", "19" = "non-esophageal Thoracic", "20" = "Vein", "21" = "Urology")

# Short names accepted in addition to the full labels and codes.
.gp_procedure_short <- c(
  anorectal = 1, aortic = 2, bariatric = 3, brain = 4, breast = 5, cardiac = 6, ent = 7,
  foregut = 8, hepatopancreatobiliary = 8, foregut_hpb = 8, hpb = 8,
  gallbladder = 9, hernia = 10, intestinal = 11, neck = 12, thyroid_parathyroid = 12,
  neck_thyoid_and_parathyroid = 12,  # spelling in the authors' spreadsheets
  obstetric_gynecologic = 13, obgyn = 13, orthopedic = 14, other_abdominal = 15,
  peripheral_vascular = 16, skin = 17, spine = 18, thoracic = 19, non_esophageal_thoracic = 19,
  vein = 20, urology = 21)

.gp_key <- function(x) gsub("[^a-z0-9]", "", tolower(as.character(x)))

.gp_scalar <- function(x, name) {
  if (is.list(x)) x <- unlist(x)
  if (length(x) != 1L || is.na(x)) stop(name, " must be a single value.", call. = FALSE)
  x
}

.gp_procedure <- function(x) {
  x <- .gp_scalar(x, "procedure")
  k <- .gp_key(x)
  if (grepl("^[0-9]+$", k) && k %in% names(.gp_procedures)) return(as.integer(k))
  full <- stats::setNames(as.integer(names(.gp_procedures)), .gp_key(.gp_procedures))
  if (k %in% names(full)) return(full[[k]])
  short <- stats::setNames(.gp_procedure_short, .gp_key(names(.gp_procedure_short)))
  if (k %in% names(short)) return(as.integer(short[[k]]))
  stop("procedure not recognised: '", x, "'. Use a code 1-21 or one of: ",
       paste(.gp_procedures, collapse = "; "), ".", call. = FALSE)
}

.gp_asa <- function(x) {
  x <- .gp_scalar(x, "asa")
  k <- sub("^asa", "", .gp_key(x))
  if (!k %in% as.character(1:5)) stop("asa must be 1, 2, 3, 4 or 5.", call. = FALSE)
  as.integer(k)
}

.gp_choice <- function(x, name, levels) {
  # levels: named integer vector, names are accepted keys (already .gp_key'd)
  x <- .gp_scalar(x, name)
  if (is.logical(x)) x <- as.integer(x)
  k <- .gp_key(x)
  if (k %in% names(levels)) return(levels[[k]])
  stop(name, " not recognised: '", x, "'.", call. = FALSE)
}

.gp_functional <- function(x) {
  .gp_choice(x, "functional_status",
             c("0" = 0L, independent = 0L, totallyindependent = 0L,
               "1" = 1L, partiallydependent = 1L, partially = 1L,
               "2" = 2L, totallydependent = 2L, dependent = 2L))
}

.gp_functional_labels <- c("0" = "totally independent", "1" = "partially dependent", "2" = "totally dependent")
