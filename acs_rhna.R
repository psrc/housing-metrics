# Retrieve published ACS data for the PSRC Regional Housing Needs Assessment
library(psrccensus)
library(magrittr)

survey_years <- c(2014, 2019, 2024)

get_acs_tbl <- function(tn){
  rs <- psrccensus::get_acs_recs(
    table.names = tn,
    geography = "county", 
    years = survey_years, 
    acs.type = 'acs5')
}

get_acs_vars <- function(v){
  rs <- psrccensus::get_acs_recs(
    variables = v,
    geography = "county", 
    years = survey_years, 
    acs.type = 'acs5',
    table.names = NULL)
}

write_rhna_acs <- function(result_list){
  openxlsx::write.xlsx(result_list, file = "rhna_acs.xlsx",
                       sheetName = names(result_list), rowNames = FALSE)
  return(invisible(NULL))
}

acs_vars <- tibble::tibble(
  table_name = c(
     "1c-Population by Age",
     "2b-HH Type",
     "3ab-Average HH Size",
     "4ab-Housing Tenure",
     "4c-Housing Tenure by Age",
     "4e-Housing Tenure by Income",
     "5b-Median HH Income",
     "5c-Median HH Income by Age",
     "7ab-Units by Tenure",
     "9a-Tenure by Bedrooms"
  ),
  variables = list(
    paste0("DP05_00", sprintf("%02d", 4:17)),
    paste0("S2501_C01_0", sprintf("%02d", c(1, 9:10, 14:15, 19, 23:24, 28))),
    "B25010_001",
    paste0("B25007_0", sprintf("%02d", c(1, 2, 12))),
    paste0("B25007_0", sprintf("%02d", setdiff(3:21, 12))),
    paste0("B25118_0", sprintf("%02d", setdiff(3:25, 14))),
    "B19013_001",
    paste0("B19049_00", 2:5),
    paste0("B25032_0", sprintf("%02d", setdiff(3:23, 13))),
    paste0("B25042_0", sprintf("%02d", setdiff(3:15, 9))) 
  )
)  

# Pull all variable-specific data
results <- lapply(acs_vars$variables, get_acs_vars)
names(results) <- acs_vars$table_name

# Table DP05 has inconsistent variable names
# -- We request the inclusive set for each year (IDs specified above)
# -- Then rely on label to drop the variables we don't want
results$`1c-Population by Age` %<>% dplyr::filter_out(grepl("(Median|ratio)", label))

# Convert pre-2017 household-type percentages to approximate counts.
# Scale uncertainty by the estimated total, treating that total as fixed.
hh_type <- results$`2b-HH Type`
occupied_totals <- hh_type %>%
  dplyr::filter(year < 2017, variable == "S2501_C01_001") %>%
  dplyr::transmute(GEOID, year, occupied_total = estimate)

if (anyDuplicated(occupied_totals[c("GEOID", "year")])) {
  stop("Duplicate occupied housing unit totals for a GEOID and year")
}

hh_type <- hh_type %>%
  dplyr::left_join(occupied_totals, by = c("GEOID", "year"))
convert_hh_type <- hh_type$year < 2017 & hh_type$variable != "S2501_C01_001"
if (any(is.na(hh_type$occupied_total[convert_hh_type]))) {
  stop("Missing occupied housing unit total for a pre-2017 household-type record")
}
hh_type$estimate[convert_hh_type] <-
  round(hh_type$estimate[convert_hh_type] / 100 * hh_type$occupied_total[convert_hh_type])
hh_type$moe[convert_hh_type] <-
  round(hh_type$moe[convert_hh_type] / 100 * hh_type$occupied_total[convert_hh_type])
hh_type$se[convert_hh_type] <-
  round(hh_type$se[convert_hh_type] / 100 * hh_type$occupied_total[convert_hh_type])
results$`2b-HH Type` <- dplyr::select(hh_type, -occupied_total)

# Rebuild regional counts from the converted county estimates, not summed percentages.
hh_type <- results$`2b-HH Type`
hh_type_variables <- paste0("S2501_C01_0", sprintf("%02d", c(9:10, 14:15, 19, 23:24, 28)))
county_geoids <- c("53033", "53035", "53053", "53061")
region_rows <- which(hh_type$year < 2017 & toupper(hh_type$GEOID) == "REGION" &
                       hh_type$variable %in% hh_type_variables)

if (anyDuplicated(hh_type[region_rows, c("year", "variable")])) {
  stop("Duplicate pre-2017 regional household-type records")
}

for (i in region_rows) {
  counties <- hh_type %>%
    dplyr::filter(year == hh_type$year[i], variable == hh_type$variable[i],
                  GEOID %in% county_geoids)
  if (nrow(counties) != length(county_geoids) ||
      !setequal(counties$GEOID, county_geoids)) {
    stop(sprintf("Expected one record for each county for year %s and variable %s",
                 hh_type$year[i], hh_type$variable[i]))
  }
  hh_type$estimate[i] <- sum(counties$estimate)
  hh_type$moe[i] <- tidycensus::moe_sum(counties$moe, estimate = counties$estimate)
}

hh_type[region_rows, ] <- psrccensus::reliability_calcs(hh_type[region_rows, ])
results$`2b-HH Type` <- hh_type

# This table must be requested whole because year_built variables differ by survey_year
results$`8ab-Tenure by Year Built` <- get_acs_tbl(tn = "B25036") %>%
  dplyr::filter_out(variable %in% paste0("B25036", sprintf("%02d", c(1, 2, 13))))

write_rhna_acs(results)
