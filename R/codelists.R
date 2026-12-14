# Example codelists, used as default codes by the table generators.
#
# A codelist is the set of codes, from one coding system, that define a
# clinical concept. In OpenSAFELY they are published on
# https://www.opencodelists.org. Users pass their own study's codelists; these
# small extracts are placeholders for dummy data only, not for research.

# ACE inhibitors (dm+d): 15 generic products (VMPs) from
# opensafely/ace-inhibitor-medications/0a044c49.
ace_inhibitor_codes <- c(
  "318859000", # Lisinopril 10mg tablets
  "318857003", # Lisinopril 2.5mg tablets
  "318860005", # Lisinopril 20mg tablets
  "318858008", # Lisinopril 5mg tablets
  "318896009", # Perindopril erbumine 2mg tablets
  "318897000", # Perindopril erbumine 4mg tablets
  "374667004", # Perindopril erbumine 8mg tablets
  "318900007", # Ramipril 1.25mg capsules
  "408040007", # Ramipril 1.25mg tablets
  "318906001", # Ramipril 10mg capsules
  "408052000", # Ramipril 10mg tablets
  "318901006", # Ramipril 2.5mg capsules
  "408050008", # Ramipril 2.5mg tablets
  "318902004", # Ramipril 5mg capsules
  "408051007"  # Ramipril 5mg tablets
)

# Hypertension (SNOMED CT): 25 codes picked at random from
# nhsd-primary-care-domain-refsets/hyp_cod/20260630.
hypertension_codes <- c(
  "10757441000119102", # Pre-existing hypertensive heart disease in mother complicating childbirth
  "118781000119108",   # Pre-existing hypertensive chronic kidney disease in mother complicating pregnancy
  "1204139007",        # Hypertension due to congenital adrenal hyperplasia
  "128001000119105",   # Hypertension concurrent and due to end stage renal disease on dialysis due to type 1 diabetes mellitus
  "132721000119104",   # Hypertensive emergency
  "194791005",         # Hypertension caused by drug
  "198944004",         # Benign essential hypertension complicating pregnancy, childbirth and the puerperium - delivered
  "198946002",         # Benign essential hypertension complicating pregnancy, childbirth and the puerperium - not delivered
  "198949009",         # Renal hypertension complicating pregnancy, childbirth and the puerperium
  "198999008",         # Pre-eclampsia or eclampsia with pre-existing hypertension - delivered
  "199000005",         # Pre-eclampsia or eclampsia with pre-existing hypertension - delivered with postnatal complication
  "199005000",         # Pre-existing hypertension complicating pregnancy, childbirth and puerperium
  "24042004",          # Chronic hypertension complicating AND/OR reason for care during puerperium
  "28119000",          # Renal hypertension
  "31407004",          # Pre-existing hypertension complicating AND/OR reason for care during puerperium
  "57684003",          # Parenchymal renal hypertension
  "70272006",          # Malignant hypertension
  "712832005",         # Supine hypertension
  "71701000119105",    # Hypertension in chronic kidney disease due to type 1 diabetes mellitus
  "73410007",          # Benign secondary renovascular hypertension
  "74451002",          # Secondary diastolic hypertension
  "766937004",         # Hypertension due to gain-of-function mutation in mineralocorticoid receptor
  "845891000000103",   # Hypertension resistant to drug therapy
  "863191000000102",   # Nocturnal hypertension
  "9901000"            # Essential hypertension complicating AND/OR reason for care during puerperium
)

