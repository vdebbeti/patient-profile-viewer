# ============================================================
# Sample Data Generator for Patient Profile Viewer
# Run this script once to create test CSV files
# Files are always saved in the same folder as this script
# ============================================================

# Save files next to this script regardless of working directory
script_dir <- tryCatch(
  dirname(rstudioapi::getSourceEditorContext()$path),
  error = function(e) getwd()
)
setwd(script_dir)
cat("Saving sample data to:", script_dir, "\n\n")

set.seed(42)

subjects <- paste0("SUBJ-", sprintf("%03d", 1:20))
n_subj   <- length(subjects)

# ── AE (Adverse Events) ──────────────────────────────────────
ae_terms <- c(
  "Nausea", "Fatigue", "Headache", "Dizziness", "Vomiting",
  "Rash", "Diarrhoea", "Insomnia", "Anaemia", "Neutropenia",
  "Alopecia", "Peripheral Neuropathy", "Hypertension", "Fever"
)
ae_sev   <- c("MILD", "MODERATE", "SEVERE")
ae_ser   <- c("N", "N", "N", "Y")

ae_rows <- lapply(subjects, function(subj) {
  n_ae <- sample(2:8, 1)
  starts <- sort(sample(1:200, n_ae))
  data.frame(
    USUBJID  = subj,
    AESTDY   = starts,
    AEENDY   = starts + sample(3:30, n_ae, replace = TRUE),
    AEDECOD  = sample(ae_terms, n_ae, replace = TRUE),
    AESEV    = sample(ae_sev, n_ae, replace = TRUE, prob = c(0.5, 0.35, 0.15)),
    AETOXGR  = sample(1:4, n_ae, replace = TRUE, prob = c(0.4, 0.35, 0.15, 0.10)),
    AESER    = sample(ae_ser, n_ae, replace = TRUE),
    AEREL    = sample(c("RELATED", "NOT RELATED", "POSSIBLY RELATED"), n_ae, replace = TRUE),
    stringsAsFactors = FALSE
  )
})
ae_df <- do.call(rbind, ae_rows)
write.csv(ae_df, "sample_AE.csv", row.names = FALSE)
cat("sample_AE.csv written:", nrow(ae_df), "rows\n")

# ── CM (Concomitant Medications) ─────────────────────────────
cm_terms <- c(
  "Paracetamol", "Ibuprofen", "Ondansetron", "Metoclopramide",
  "Lorazepam", "Dexamethasone", "Filgrastim", "Metformin",
  "Atorvastatin", "Omeprazole", "Aspirin", "Amlodipine"
)
cm_cats  <- c("ANALGESIC", "ANTIEMETIC", "SUPPORTIVE", "ANTIDIABETIC",
              "CARDIOVASCULAR", "GASTROINTESTINAL")

cm_rows <- lapply(subjects, function(subj) {
  n_cm <- sample(1:5, 1)
  starts <- sort(sample(-10:200, n_cm))
  data.frame(
    USUBJID  = subj,
    CMSTDY   = starts,
    CMENDY   = starts + sample(7:120, n_cm, replace = TRUE),
    CMDECOD  = sample(cm_terms, n_cm, replace = TRUE),
    CMCAT    = sample(cm_cats, n_cm, replace = TRUE),
    stringsAsFactors = FALSE
  )
})
cm_df <- do.call(rbind, cm_rows)
write.csv(cm_df, "sample_CM.csv", row.names = FALSE)
cat("sample_CM.csv written:", nrow(cm_df), "rows\n")

# ── DS (Disposition) ─────────────────────────────────────────
ds_terms <- c(
  "RANDOMIZED", "COMPLETED", "DISCONTINUED DUE TO AE",
  "DISCONTINUED BY SUBJECT", "LOST TO FOLLOW-UP",
  "PROTOCOL DEVIATION", "END OF STUDY"
)
ds_cats  <- c("ENROLLMENT", "ON STUDY", "OFF STUDY")

ds_rows <- lapply(subjects, function(subj) {
  events <- c("RANDOMIZED")
  days   <- c(1)
  # most complete, some discontinue
  if (runif(1) < 0.75) {
    events <- c(events, "END OF STUDY")
    days   <- c(days, sample(180:210, 1))
  } else {
    events <- c(events, sample(ds_terms[-c(1,7)], 1))
    days   <- c(days, sample(30:150, 1))
  }
  data.frame(
    USUBJID = subj,
    DSSTDY  = days,
    DSDECOD = events,
    DSCAT   = c("ENROLLMENT", "OFF STUDY")[seq_along(events)],
    stringsAsFactors = FALSE
  )
})
ds_df <- do.call(rbind, ds_rows)
write.csv(ds_df, "sample_DS.csv", row.names = FALSE)
cat("sample_DS.csv written:", nrow(ds_df), "rows\n")

cat("\nAll sample files created in:", getwd(), "\n")
cat("Now run: shiny::runApp('app.R')\n")
