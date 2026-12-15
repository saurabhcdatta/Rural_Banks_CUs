## after 3_callreport.R (version 1.0): the 463, written straight into the 2.0 folder
ref_list <- cr[qidx == max(qidx) & rural == 1L & assets_tot >= 1e6,
               .(cu_number, charter_type = cu_type, hq_fips = fips)]
nrow(ref_list)                      ## LOOK -- must be 463
ref_list[, .N, by = charter_type]   ## LOOK -- types 1 and 2 only
fwrite(ref_list, "S:/Projects/Rural Coverage/ROAD Act Rural Depository Study/Version2_CU&Banks/Analysis/data/reference/legacy_rural_cus_2026Q1.csv")