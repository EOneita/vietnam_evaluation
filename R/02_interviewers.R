## Interviewer variable for df_combined (coding confirmed by the project team, 30 Nov 2026)
## Assumes prep_real.R has been sourced: df_combined = rbind(pre_control, pre_treatment, post_control, post_treatment) subsets.
suppressPackageStartupMessages({library(dplyr); library(stringi)})

raw_interviewer <- c(
  as.character(pre_control$interview_details_ten_viet_tat_cua_nguoi_phong_van),
  as.character(pre_treatment$interview_details_ten_viet_tat_cua_nguoi_phong_van),
  as.character(post_control$interviewer_initials),
  as.character(post_treatment$interviewer_initials))
stopifnot(length(raw_interviewer) == nrow(df_combined))

# normalise: strip whitespace/line breaks, remove diacritics (Đ -> D), upper case
clean_initials <- function(x) {
  x <- gsub("[[:space:]]+", "", x)
  x <- stri_trans_general(x, "Latin-ASCII")
  toupper(x)
}

# Coding A (primary), confirmed by the project team (30 Nov 2026):
#   CTD and CTTD are different people; DA/ĐA = NDA (Nguyễn Đức Anh); PT = PTPT (Phạm Thị Phương Thúy);
#   VPH (2022, Vũ Phương Hoa) and VQH (2025, Võ Quốc Hiếu) are different people; L = TTL (Cô Lê); S = Sơn;
#   other one-off 2022 entries were Vinh University students who joined the interview group (pooled as "Students").
#   Assumed typos: CFD -> CTD, CTTF -> CTTD.
# Coding B (sensitivity): each student kept as a separate interviewer; assumed typos not corrected.
code_interviewer <- function(x, scheme = c("A", "B")) {
  scheme <- match.arg(scheme)
  y <- clean_initials(x)
  out <- dplyr::case_when(
    y %in% c("CTD") ~ "CTD",
    y %in% c("CFD") ~ if (scheme == "A") "CTD" else "CFD",
    y %in% c("CTTD", "CTTDP") ~ "CTTD",
    y %in% c("CTTF") ~ if (scheme == "A") "CTTD" else "CTTF",
    y %in% c("NDA", "DA") ~ "NDA",
    y %in% c("PTPT", "PT") ~ "PTPT",
    y %in% c("CXH", "XH") ~ "CXH",
    y %in% c("VPH") ~ "VPH",
    y %in% c("VQH") ~ "VQH",
    y %in% c("TTL", "L") ~ "TTL",
    y %in% c("NHT") ~ "NHT",
    y %in% c("S") ~ "SON",
    TRUE ~ if (scheme == "A") "Students" else paste0("Student_", y))
  out
}

df_combined$interviewer_raw <- raw_interviewer
df_combined$interviewer   <- factor(code_interviewer(raw_interviewer, "A"))
df_combined$interviewer_B <- factor(code_interviewer(raw_interviewer, "B"))
