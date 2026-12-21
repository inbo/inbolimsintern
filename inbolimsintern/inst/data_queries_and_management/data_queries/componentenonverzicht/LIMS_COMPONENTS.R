
qry <- "
select c.ANALYSIS, c.NAME, c.REPORTABLE,
 nversions = count(c.VERSION),
 minversion = min(c.VERSION), maxversion = max(c.VERSION),
 lastchange = max(CHANGED_ON)
from COMPONENT c inner join ANALYSIS a on c.ANALYSIS = a.NAME and c.VERSION = a.VERSION
where a.GROUP_NAME not in ('GENETICA')
group by c.ANALYSIS, c.NAME, c.REPORTABLE
order by  c.ANALYSIS, c.NAME
"
library(dplyr)
library(stringr)
library(readr)

library(dplyr)
library(stringr)
library(readr)

# ==============================================================================
# 1. READ DATASET
# ==============================================================================
# Read directly from Clipboard (copied from SQL Server with headers)
df <- read_tsv(clipboard(), show_col_types = FALSE)


# ==============================================================================
# 2. VECTORIZED & NA-SAFE LOGIC FUNCTIONS
# ==============================================================================

map_generic_name_single <- function(analysis, name) {
  if (is.na(analysis) || is.na(name)) return(NA_character_)

  an_up   <- toupper(as.character(analysis))
  nm_up   <- toupper(as.character(name))
  nm_trim <- str_trim(as.character(name))

  # Step 1: Explicit Weight & Volume Handling
  if (grepl("\\bGEW(ICHT)?\\b", nm_up)) return("gewicht")
  if (grepl("\\bVOL(UME)?\\b", nm_up))  return("volume")

  # Step 2: Quality Control & Technical Metadata to Drop
  ignored <- c("DUMMYCALC", "OPMERKING", "GOLFLENGTE", "ABSORBANTIE",
               "RECIP", "FILTRATIE", "VERDUNNING", "TITER", "REAGENS",
               "VERSCHIL", "STAAL", "BLANCO", "HELLING")

  if (any(sapply(ignored, function(k) grepl(k, nm_up, fixed = TRUE)))) {
    return(NA_character_)
  }

  # Step 3: Dry Substance & Moisture
  if (grepl("^DS(\\.|\\(|$)", nm_up)) return("DS")
  if (grepl("VOCHT", nm_up)) return("MOISTURE")

  # Step 4: CEC & Exchangeable Cations (EXCH.Prefix)
  if (grepl("EXCH", nm_up) || grepl("CMOL", nm_up)) {
    if (grepl("ACID", nm_up)) return("EXCH.Acid")
    if (grepl("CEC", nm_up))  return("CEC")

    elem <- str_extract(nm_up, "(?<=EXCH[\\._])(AL|CA|FE|K|MG|MN|NA|H|P)\\b")
    if (is.na(elem)) {
      elem <- str_extract(nm_up, "\\b(AL|CA|FE|K|MG|MN|NA|H|P)\\b")
    }
    if (!is.na(elem)) return(paste0("EXCH.", str_to_title(elem)))
  }

  # Step 5: Oxalate Extractable Elements (OXAL.Prefix)
  if (grepl("OXAL", nm_up) || grepl("_OX_", nm_up)) {
    elem <- str_extract(nm_up, "(?<=OXAL[\\._])(AL|FE|P)\\b")
    if (is.na(elem)) {
      elem <- str_extract(nm_up, "\\b(AL|FE|P)\\b")
    }
    if (!is.na(elem)) return(paste0("OXAL.", str_to_title(elem)))
  }

  # Step 6: Chlorine / Chloride Variants (CL_ICP, CL_CFA, CL_UL, Cl)
  if (grepl("^CL(_|\\b)", nm_up)) {
    if (grepl("ICP", nm_up) || grepl("ICP", an_up)) return("T.Cl")
    return("Cl")
  }

  # Step 7: Nitrogen Fractions
  if (grepl("NH4", nm_up)) return("NH4_N")
  if (grepl("NO3", nm_up)) return("NO3_N")
  if (grepl("NO2", nm_up)) return("NO2_N")
  if (nm_up %in% c("D.N", "DON", "N_DON")) return("DON")
  if (nm_up %in% c("T.N", "T.N.DS", "TOT N_%DS", "TN", "TOTAAL N", "N.DS", "KJELD.N", "KJ_N_%DS")) return("TN")

  # Step 8: Carbon Fractions
  if (nm_up %in% c("DOC", "C_DOC", "DOC_METING")) return("DOC")
  if (nm_up %in% c("NPOC", "C_NPOC")) return("NPOC")
  if (nm_up %in% c("T.C.DS", "TOT C_%DS", "TOTC_%DS", "TC", "TOT C_%")) return("TC")
  if (nm_up %in% c("T.OC.DS", "TOC_%DS", "WB.OC.DS", "OC_%", "TOC_%", "HWC.OC.DS")) return("TOC")
  if (nm_up %in% c("T.IC.DS", "TIC_%DS", "TIC_%")) return("TIC")

  # Step 9: Total Elements / Digestion Metals
  elements <- c("Al", "As", "Ca", "Cd", "Co", "Cr", "Cu", "Fe", "Hg", "K",
                "Mg", "Mn", "Mo", "Na", "Ni", "P", "Pb", "S", "Sb", "Se", "Si", "Zn")

  for (e in elements) {
    if (grepl(paste0("\\b", e, "\\b"), nm_trim, ignore.case = TRUE) ||
        startsWith(toupper(nm_trim), toupper(e))) {
      if (any(sapply(c("ICP", "MINMET", "MET_", "HG_", "VLARISUB_C"), function(p) grepl(p, an_up)))) {
        return(paste0("T.", str_to_title(e)))
      } else {
        return(str_to_title(e))
      }
    }
  }

  # Step 10: pH, EC & Water Parameters
  if (grepl("PH", nm_up)) {
    if (grepl("CACL2", nm_up)) return("pH_CaCl2")
    if (grepl("KCL", nm_up))   return("pH_KCl")
    return("pH_H2O")
  }
  if (grepl("EC", nm_up)) return("EC")
  if (nm_up %in% c("ALK", "ALKALINITEIT", "TAM", "TAP", "CO3", "HCO3", "OH")) return(str_to_title(nm_trim))
  if (nm_up %in% c("BD", "T.BD")) return("Bulk_Density")

  return(nm_trim)
}

map_generic_name <- Vectorize(map_generic_name_single, USE.NAMES = FALSE)

map_element_parameter <- function(generic_name) {
  if (all(is.na(generic_name))) return(rep(NA_character_, length(generic_name)))

  g_up <- toupper(generic_name)

  case_when(
    is.na(generic_name) ~ NA_character_,

    # Generic Measurement Steps
    g_up == "GEWICHT" ~ "gewicht",
    g_up == "VOLUME"  ~ "volume",

    # Extract elemental symbols (Including Chlorine: CL)
    grepl("(FE|AL|CA|MG|K|NA|MN|ZN|CU|CD|PB|CR|CO|NI|AS|SE|MO|SB|SI|HG|S|CL)\\b", g_up) ~
      str_to_title(str_extract(g_up, "(FE|AL|CA|MG|K|NA|MN|ZN|CU|CD|PB|CR|CO|NI|AS|SE|MO|SB|SI|HG|S|CL)\\b")),

    # Nitrogen Group
    g_up %in% c("TN", "NH4_N", "NO3_N", "NO2_N", "DON") ~ "N",

    # Carbon Group
    g_up %in% c("TC", "TOC", "TIC", "DOC", "NPOC") ~ "C",

    # Phosphorus Group
    grepl("P\\b", g_up) ~ "P",

    # Physical & Water Parameters
    startsWith(g_up, "PH") ~ "pH",
    startsWith(g_up, "EC") ~ "EC",
    g_up %in% c("DS", "MOISTURE") ~ "Dry_Matter",
    g_up %in% c("CO3", "HCO3", "OH", "ALKALINITY", "TAM", "TAP") ~ "Alkalinity",

    TRUE ~ generic_name
  )
}


# ==============================================================================
# 3. APPLY MAPPINGS
# ==============================================================================

df_processed <- df %>%
  mutate(
    GENERIC_NAME      = map_generic_name(ANALYSIS, NAME),
    ELEMENT_PARAMETER = map_element_parameter(GENERIC_NAME)
  )

# Inspect targeted Chlorine and Oxalate test cases
df_processed %>%
  filter(grepl("CL", NAME, ignore.case = TRUE) | grepl("OXAL", NAME, ignore.case = TRUE)) %>%
  select(ANALYSIS, NAME, GENERIC_NAME, ELEMENT_PARAMETER) %>%
  distinct() %>%
  print(n = 30)
