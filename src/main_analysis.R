###############################################################################
# LIBRARIES
###############################################################################

library(readxl)
library(ggplot2)
library(dplyr)
library(readr)
library(stringr)
library(httr)
library(jsonlite)
library(ggsci)
library(tidyverse)
library(igraph)
library(httr)
library(jsonlite)
library(wbstats)
library(rvest)
library(tidyr)
library(purrr)
library(pheatmap)
library(writexl)
library(ggbreak)
library(metafor)
library(openxlsx)



###############################################################################
# 1. DATA INPUT
###############################################################################
# This section reads the external files that contain the data used for the analysis.

# Load the Excel sheet

data <- read_xlsx(
  "~/mentalHealth/data/data.xlsx",
  col_types = "text",  # Importa todo como character
  guess_max = 500000   # Evita problemas en la detección de tipos
)

# Import the dataframe with the indicators
indicators_df <- read_xlsx("/home/davidtdep/mentalHealth/data/column_names.xlsx")


# Read the file into a dataframe
scimago_data <- read_delim("~/mentalHealth/data/scimagojr2023.csv", delim = ";")


# Input the filtered dataset
data_filtered <- read.csv("~/mentalHealth/data/data_filtered.csv", check.names = FALSE)
names(data_filtered)[1] <- "id"  # o el nombre que le corresponda


###############################################################################
# 2. DATA DEPURATION
###############################################################################
# This section cleans and normalizes the data, merges it, and modifies columns.

# Function to clean and standardize journal names
normalize_text <- function(x) {
  x %>%
    str_trim() %>%                     # Remove spaces at the beginning and end
    str_to_lower() %>%                 # Convert to lowercase
    str_replace_all("[^a-z0-9 ]", "")  # Remove special characters
}

# Normalize names in both datasets
data <- data %>% mutate(SO_clean = normalize_text(SO))
scimago_data <- scimago_data %>% mutate(Title_clean = normalize_text(Title))

# Add quartile and H-index to 'data'
data <- data %>%
  left_join(scimago_data %>% select(Title_clean, `SJR Best Quartile`, `H index`), 
            by = c("SO_clean" = "Title_clean"))

# Copy values to the original columns
data <- data %>%
  mutate(Cuartil = `SJR Best Quartile`,
         `Índice H` = `H index`)

# Check that the data was added correctly
head(data %>% select(SO, Cuartil, `Índice H`))

# Replace "-" with NA in the Cuartil column
data <- data %>%
  mutate(Cuartil = na_if(Cuartil, "-"))

# Remove the columns "SJR Best Quartile" and "H index"
data <- data %>% select(-`SJR Best Quartile`, -`H index`)


# Convert PY and TC and Hindex to numeric
data$PY <- as.numeric(data$PY)
data$TC <- as.numeric(data$TC)


# Reemplazar "yes" por "Yes" en la columna
data$`Mental health care delivery` <- ifelse(data$`Mental health care delivery` == "yes", "Yes", 
                                             data$`Mental health care delivery`)

# Replace certain incoherent values in $income
data$income <- ifelse(data$income %in% c("NO TIENE", "0"), NA, data$income)

# Replace certain incoherent values in $region
data$region[data$region == "NO TIENE"] <- NA



# Identificar columnas categóricas (Yes/No/NA) en 49:124
categorical_cols <- sapply(data[, 49:125], function(col_x) {
  all(col_x %in% c("Yes", "No", NA))
})



# Rename original dataset
data_original <- data

# Eliminate some types of articles for analyses
data <- data %>%
  filter(!(DT %in% c("ARTICLE IN PRESS", 
                     "BOOK CHAPTER", 
                     "CONFERENCE PAPER", 
                     "CONFERENCE REVIEW", 
                     "ERRATUM", 
                     "RETRACTED")))

##### Eliminate every numeric indicator column
data <- data[, -c(49:120, 122)]








###############################################################################
# 4. EXTRACT AND MERGE WB INDICATORS INTO data_filtered
###############################################################################

# extract the IDs of WB indicators
wb_indicators <- indicators_df$WB[!is.na(indicators_df$WB)]

# Eliminate the "MANUAL" and "ALREADY IMPORTED" values
wb_indicators <- setdiff(wb_indicators, "MANUAL")
wb_indicators <- setdiff(wb_indicators, "ALREADY IMPORTED")

# Obtener los datos
wb_data_df <- wb_data(indicator = wb_indicators)

# Renombrar columnas usando sus etiquetas ya existentes en los atributos
for(i in 5:ncol(wb_data_df)){
  colnames(wb_data_df)[i] <- attr(wb_data_df[[i]], "label")
}

# Extract only rows with a region
data_filtered <- data %>%
  filter(!is.na(region))


###### Normalize format for country names in data
wb_data_df$country <- toupper(wb_data_df$country)

# Check for different countries
setdiff(data_filtered$country, wb_data_df$country)

# Normalize different couuntries
correction_countries <- c(
  "TAIWAN" = "CHINA",
  "CZECH REPUBLIC" = "CZECHIA",
  "YUGOSLAVIA" = "SERBIA",  # o "SERBIA Y MONTENEGRO" según el contexto
  "EGYPT" = "EGYPT, ARAB REP.",
  "SUIZA" = "SWITZERLAND",
  "ENGLAND" = "UNITED KINGDOM",
  "BRASIL" = "BRAZIL",
  "RUSSIA" = "RUSSIAN FEDERATION",
  "ISLAND" = "ICELAND",
  "DINAMARK" = "DENMARK",
  "IRAN" = "IRAN, ISLAMIC REP.",
  "TURKEY" = "TURKIYE",
  "VENEZUELA" = "VENEZUELA, RB",
  "SLOVAKIA" = "SLOVAK REPUBLIC",
  "SOUTH KOREA" = "KOREA, REP.",
  "SYRIAN" = "SYRIAN ARAB REPUBLIC",
  "YEMEN" = "YEMEN, REP.",
  "PALESTINE" = "WEST BANK AND GAZA"
)

data_filtered$country <- ifelse(data_filtered$country %in% names(correction_countries),
                                correction_countries[data_filtered$country],
                                data_filtered$country)

# Rename the column PY to "date"
colnames(data_filtered)[colnames(data_filtered) == "PY"] <- "date"


# Merge wb indicators with data_filtered by $country
data_filtered <- data_filtered %>%
  left_join(wb_data_df[, c("date", "country", colnames(wb_data_df)[5:16])], by = c("date", "country"))

# Query income groups classification accordign to the WB
income_groups <- wb_cachelist$countries %>%
  select(iso3c, country, region, income_level)

# Rename the columne income in data_filtered to merge the correct income groups
colnames(data_filtered)[colnames(data_filtered) == "income"] <- "income_level"

# Normalize the country names in income_groups
income_groups$country <- toupper(income_groups$country)

# Check for different countries
setdiff(data_filtered$country, income_groups$country)

# Fix some country names in data_filtered for income_group 
correction_countries <- c(
  "CZECHIA" = "CZECH REPUBLIC",
  "TURKIYE" = "TURKEY",
  "VIET NAM" = "VIETNAM"
)

data_filtered$country <- ifelse(data_filtered$country %in% names(correction_countries),
                                correction_countries[data_filtered$country],
                                data_filtered$country)

# Merge the correct income group in data_filtered from income_group
data_filtered <- data_filtered %>%
  left_join(income_groups %>% select(country, income_level), by = "country") %>%
  mutate(income_level = coalesce(income_level.y, income_level.x)) %>%
  select(-income_level.x, -income_level.y)  # Eliminar columnas temporales


# Change the income_level column position
data_filtered <- data_filtered %>%
  relocate(colnames(data_filtered)[64], .before = colnames(data_filtered)[21])












###############################################################################
# 5. EXTRACT AND MERGE GHO INDICATORS INTO data_filtered
###############################################################################

# Query indicators info from GHO
url <- "https://ghoapi.azureedge.net/api/Indicator"
response <- GET(url)
indicators <- fromJSON(content(response, "text"), flatten = TRUE)

# Show the indicators IDs
WHO_indicators <- indicators$value

# Check for different indicator names
setdiff(indicators_df$GHO, WHO_indicators$IndicatorName)

# Fix the differences
correction_GHO_indicators <- c(
  "Healthy life expectancy (HALE) at birth" = "Healthy life expectancy (HALE) at birth (years)",
  "Mental health day treatment facilities, per 100,000" = "Mental health day treatment facilities (per 100,000)",
  "Nurses working in mental health sector (per 100 000)" = "Nurses working in mental health sector (per 100,000)",
  "Policy and financing" = "Mental health policy",
  "Mental health care delivery" = "Stand-alone mental health legislation"
)


indicators_df$GHO <- ifelse(indicators_df$GHO %in% names(correction_GHO_indicators),
                            correction_GHO_indicators[indicators_df$GHO],
                            indicators_df$GHO)


####### Download GHO indicators data
# Step 2: Match indicators based on IndicatorName
matched_indicators <- WHO_indicators %>%
  filter(IndicatorName %in% indicators_df$GHO) %>%
  select(IndicatorCode, IndicatorName) %>%
  na.omit()

# Step 3: Fetch country abbreviations and full names from WHO
country_url <- "https://ghoapi.azureedge.net/api/DIMENSION/COUNTRY/DimensionValues"
country_response <- GET(country_url)
countries_df <- fromJSON(content(country_response, "text"), flatten = TRUE)$value %>%
  select(Code, Title) %>%
  rename(COUNTRY = Code, COUNTRY_NAME = Title)

# Step 4: Function to fetch data, filtering only general values
get_indicator_data <- function(indicator_code, indicator_name) {
  url <- paste0("https://ghoapi.azureedge.net/api/", indicator_code)
  response <- GET(url)
  
  if (status_code(response) == 200) {
    content_data <- content(response, "text", encoding = "UTF-8")
    json_data <- fromJSON(content_data, flatten = TRUE)
    
    if (!is.null(json_data$value)) {
      df <- as.data.frame(json_data$value)
      
      # Adjust column names to handle potential case differences
      names(df) <- tolower(names(df))
      
      # Ensure required columns exist
      required_cols <- c("spatialdim", "timedim", "numericvalue")
      if (all(required_cols %in% names(df))) {
        
        # Filter only general data (without sex, age, or other dimensions)
        df <- df %>%
          filter(is.na(dim1) | dim1 == "BTSX") %>%  # "BTSX" means both sexes
          select(COUNTRY = spatialdim, YEAR = timedim, VALUE = numericvalue) %>%
          mutate(INDICATOR = indicator_name)
        
        return(df)
      }
    }
  }
  return(NULL)
}

# Step 5: Get data for each matched indicator safely
data_list <- map2(
  matched_indicators$IndicatorCode,
  matched_indicators$IndicatorName,
  ~ get_indicator_data(.x, .y)
)

# Remove NULL entries
data_list <- compact(data_list)

# Step 6: Combine all data into one dataframe
gho_data_df <- bind_rows(data_list)

# Step 7: Merge with country names to get full country names
gho_data_df <- gho_data_df %>%
  left_join(countries_df, by = "COUNTRY") %>%
  select(COUNTRY = COUNTRY_NAME, YEAR, VALUE, INDICATOR)



#### Reorganize gho_data_df
gho_data_df <- pivot_wider(
  data = gho_data_df,
  id_cols = c(COUNTRY, YEAR),
  names_from = INDICATOR,
  values_from = VALUE
)

# Rename YEAR and COUNTRY columns
colnames(gho_data_df)[colnames(gho_data_df) == "YEAR"] <- "date"
colnames(gho_data_df)[colnames(gho_data_df) == "COUNTRY"] <- "country"


# Normalize country names in gho_data_df$country
gho_data_df$country <- toupper(gho_data_df$country)


# Check the differences in country names
setdiff(data_filtered$country, gho_data_df$country)

# Rename some countries in data_filtered to match gho_data_df
correction_countries <- c(
  "UNITED STATES" = "UNITED STATES OF AMERICA",
  "UNITED KINGDOM" = "UNITED KINGDOM OF GREAT BRITAIN AND NORTHERN IRELAND",
  "CZECH REPUBLIC" = "CZECHIA",
  "EGYPT, ARAB REP." = "EGYPT",
  "NETHERLANDS" = "NETHERLANDS (KINGDOM OF THE)",
  "IRAN, ISLAMIC REP." = "IRAN (ISLAMIC REPUBLIC OF)",
  "PUERTO RICO" = "PUERTO RICO",  # No aparece en gho_data_df, podrías mantenerlo o decidir cómo tratarlo
  "TANZANIA" = "UNITED REPUBLIC OF TANZANIA",
  "TURKEY" = "TÜRKIYE",
  "VENEZUELA, RB" = "VENEZUELA (BOLIVARIAN REPUBLIC OF)",
  "SLOVAK REPUBLIC" = "SLOVAKIA",
  "BERMUDA" = "BERMUDA",  # No está en gho_data_df, podrías decidir cómo tratarlo
  "KOREA, REP." = "REPUBLIC OF KOREA",
  "VIETNAM" = "VIET NAM",
  "MOLDOVA" = "REPUBLIC OF MOLDOVA",
  "BOLIVIA" = "BOLIVIA (PLURINATIONAL STATE OF)",
  "YEMEN, REP." = "YEMEN",
  "WEST BANK AND GAZA" = "WEST BANK AND GAZA",  # No aparece en gho_data_df
  "KOSOVO" = "KOSOVO"  # No aparece en gho_data_df
)

# Apply changes
data_filtered <- data_filtered %>%
  mutate(country = recode(country, !!!correction_countries))



# Merge the GHO indicators into data_filtered by country and date columns
data_filtered <- data_filtered %>%
  left_join(gho_data_df, by = c("country", "date"))




###############################################################################
# 5. EXTRACT AND MERGE MANUAL WHO INDICATORS INTO data_filtered
###############################################################################

# Input the datasets
'REGIONAL_Health researchers (in full-time equivalent) per million inhabitants, by WHO Region' <- 
  read.csv("~/mentalHealth/data/indicators/GHO/Health researchers (in full-time equivalent) per million inhabitants, by WHO Region.csv")

'REGIONAL_Official development assistance (ODA) for medical research and basic health sectors per capita, by region.csv' <-
  read.csv("~/mentalHealth/data/indicators/GHO/Official development assistance (ODA) for medical research and basic health sectors per capita, by region.csv")

#### Re-arrange and merge in one dataset
# Get the original dataframe names
df_name_1 <- deparse(substitute(`REGIONAL_Health researchers (in full-time equivalent) per million inhabitants, by WHO Region`))
df_name_2 <- deparse(substitute(`REGIONAL_Official development assistance (ODA) for medical research and basic health sectors per capita, by region.csv`))

# Convert the first dataset to long format
gho_manual_df <- `REGIONAL_Health researchers (in full-time equivalent) per million inhabitants, by WHO Region` %>%
  rename(region = Location) %>%  # Rename the region column
  pivot_longer(cols = -region, names_to = "date", values_to = df_name_1) %>%
  mutate(date = as.numeric(gsub("X", "", date)))  # Remove "X" and convert to numeric

# Convert the second dataset to long format
oda_df <- `REGIONAL_Official development assistance (ODA) for medical research and basic health sectors per capita, by region.csv` %>%
  rename(region = Location) %>%  # Rename the region column
  pivot_longer(cols = -region, names_to = "date", values_to = df_name_2) %>%
  mutate(date = as.numeric(gsub("X", "", date)))  # Remove "X" and convert to numeric

# Merge both datasets, ensuring all years are included
gho_manual_df <- full_join(gho_manual_df, oda_df, by = c("region", "date")) %>%
  arrange(region, date)  # Sort by region and date



#### Merge with data filtered
setdiff(gho_manual_df$region, data_filtered$region)

data_filtered <- data_filtered %>%
  left_join(gho_manual_df, by = c("date", "region"))













###############################################################################
# 6. EXTRACT AND MERGE OWID INDICATORS INTO data_filtered
###############################################################################


# Filtrar URLs válidas
valid_urls <- indicators_df$OWID[!is.na(indicators_df$OWID) & indicators_df$OWID != "MANUAL"]



# Función para obtener y renombrar los datasets
get_owid_data <- function(url) {
  full_url <- paste0(url, ".csv?useColumnShortNames=true")
  df <- read_csv(full_url, show_col_types = FALSE)
  
  # Columnas a conservar (Entity, Code, Year y columnas específicas del indicador)
  indicator_cols <- setdiff(names(df), c("Entity", "Code", "Year", "owid_region"))
  
  # Renombrar columnas del indicador agregando prefijo del indicador
  prefix <- gsub("https://ourworldindata.org/grapher/", "", url)
  indicator_cols_new <- paste(prefix, indicator_cols, sep = "__")
  colnames(df)[colnames(df) %in% indicator_cols] <- indicator_cols_new
  
  # Retornar dataset renombrado
  df %>% select(Entity, Code, Year, all_of(indicator_cols_new))
}

# Descargar y combinar datasets
owid_data_df <- reduce(map(valid_urls, get_owid_data), full_join, by = c("Entity", "Code", "Year"))


# Change some column names from owid_data_df
colnames(owid_data_df)[colnames(owid_data_df) == "Year"] <- "date"
colnames(owid_data_df)[colnames(owid_data_df) == "Entity"] <- "country"

# Normalize country names from owid_data_df$country
owid_data_df$country <- toupper(owid_data_df$country)


# Check the differences in country names
setdiff(data_filtered$country, owid_data_df$country)

# Adjust the country names from data_filtered to match owid_data_df
data_filtered <- data_filtered %>%
  mutate(country = case_when(
    country == "UNITED STATES OF AMERICA" ~ "UNITED STATES",
    country == "UNITED KINGDOM OF GREAT BRITAIN AND NORTHERN IRELAND" ~ "UNITED KINGDOM",
    country == "NETHERLANDS (KINGDOM OF THE)" ~ "NETHERLANDS",
    country == "RUSSIAN FEDERATION" ~ "RUSSIA",
    country == "IRAN (ISLAMIC REPUBLIC OF)" ~ "IRAN",
    country == "UNITED REPUBLIC OF TANZANIA" ~ "TANZANIA",
    country == "TÜRKIYE" ~ "TURKEY",
    country == "VENEZUELA (BOLIVARIAN REPUBLIC OF)" ~ "VENEZUELA",
    country == "REPUBLIC OF KOREA" ~ "SOUTH KOREA",
    country == "VIET NAM" ~ "VIETNAM",
    country == "SYRIAN ARAB REPUBLIC" ~ "SYRIA",
    country == "REPUBLIC OF MOLDOVA" ~ "MOLDOVA",
    country == "BOLIVIA (PLURINATIONAL STATE OF)" ~ "BOLIVIA",
    country == "WEST BANK AND GAZA" ~ "PALESTINE",
    TRUE ~ country  # conserva todos los demás valores que no necesitan cambio
  ))



# Merge owid indicators into data_filtered by country and date
data_filtered <- data_filtered %>%
  left_join(owid_data_df, by = c("country", "date"))









###############################################################################
# 7. EXTRACT AND MERGE MANUAL OWID INDICATORS INTO data_filtered
###############################################################################

# Input the manually downloaded OWID dataset
"Share-of-population-living-in-extreme-poverty" <- read.csv("~/mentalHealth/data/indicators/OWID/share-of-population-living-in-extreme-poverty.csv")
Deaths <- read.csv("~/mentalHealth/data/indicators/OWID/deaths.csv")

# Change the names of some columns
colnames(`Share-of-population-living-in-extreme-poverty`)[colnames(`Share-of-population-living-in-extreme-poverty`) == "Year"] <- "date"
colnames(`Share-of-population-living-in-extreme-poverty`)[colnames(`Share-of-population-living-in-extreme-poverty`) == "Country"] <- "country"
colnames(`Share-of-population-living-in-extreme-poverty`)[colnames(`Share-of-population-living-in-extreme-poverty`) == "Share.below..2.15.a.day"] <- "Share-of-population-living-in-extreme-poverty"

colnames(Deaths)[colnames(Deaths) == "Year"] <- "date"
colnames(Deaths)[colnames(Deaths) == "Entity"] <- "country"
colnames(Deaths)[colnames(Deaths) == "Deaths...Sex..all...Age..all...Variant..estimates"] <- "Deaths"


# Normalize country names from owid_data_df$country
`Share-of-population-living-in-extreme-poverty`$country <- 
  toupper(`Share-of-population-living-in-extreme-poverty`$country)

Deaths$country <- 
  toupper(Deaths$country)


# Check the differences in country names
setdiff(data_filtered$country, `Share-of-population-living-in-extreme-poverty`$country)
setdiff(data_filtered$country, Deaths$country)


# Normalize country names in data_filtered to match `Share-of-population-living-in-extreme-poverty`
correction_countries <- c(
  "ARGENTINA (URBAN)" = "ARGENTINA",
  "CHINA (RURAL)" = "CHINA",
  "CHINA (URBAN)" = "CHINA",
  "COLOMBIA (URBAN)" = "COLOMBIA",
  "BOLIVIA (URBAN)" = "BOLIVIA",
  "ECUADOR (URBAN)" = "ECUADOR",
  "HONDURAS (URBAN)" = "HONDURAS",
  "INDIA (RURAL)" = "INDIA",
  "INDIA (URBAN)" = "INDIA",
  "MICRONESIA (COUNTRY)" = "MICRONESIA",
  "MICRONESIA (COUNTRY) (URBAN)" = "MICRONESIA",
  "RWANDA (RURAL)" = "RWANDA",
  "SURINAME (URBAN)" = "SURINAME",
  "URUGUAY (URBAN)" = "URUGUAY"
)


# Apply changes
`Share-of-population-living-in-extreme-poverty` <- `Share-of-population-living-in-extreme-poverty` %>%
  mutate(country = recode(country, !!!correction_countries))


# Merge the dataset into data_filtered
data_filtered <- data_filtered %>%
  left_join(`Share-of-population-living-in-extreme-poverty`, by = c("date", "country"))

data_filtered <- data_filtered %>%
  left_join(Deaths, by = c("date", "country"))






###############################################################################
# 8. ADD COLUMN CORRESPONDING TO A MANUAL WB INDICATOR
###############################################################################

# Input
"Corruption Perception Index" <- read_excel("~/mentalHealth/data/indicators/WB/Corruption Perception Index.xlsx")

# Filter only the CPI scores
`Corruption Perception Index` <- `Corruption Perception Index` %>%
  filter(Indicator == "Corruption Perceptions Index Score")


# Change the structure of the dataframe
`Corruption Perception Index` <- `Corruption Perception Index` %>%
  pivot_longer(
    cols = `2012`:`2023`,      # Seleccionamos las columnas de años
    names_to = "date",         # Nuevo nombre para la columna de años
    values_to = "`Corruption Perception Index`"    # Nuevo nombre para los valores de corrupción
  )


# Eliminate some unnecessary columns
`Corruption Perception Index` <- `Corruption Perception Index`[, -c(1,3:8)]

# Rename some columns
colnames(`Corruption Perception Index`)[colnames(`Corruption Perception Index`) == "Economy Name"] <- "country"

# Normalize the country names
`Corruption Perception Index`$country <- 
  toupper(`Corruption Perception Index`$country)


# Check the differences in country names
setdiff(data_filtered$country, `Corruption Perception Index`$country)

# Rename some countries in the df of the indicator
`Corruption Perception Index` <- `Corruption Perception Index` %>%
  mutate(country = case_when(
    country == "EGYPT, ARAB REP." ~ "EGYPT",
    country == "RUSSIAN FEDERATION" ~ "RUSSIA",
    country == "IRAN, ISLAMIC REP." ~ "IRAN",
    country == "KOREA, REP." ~ "SOUTH KOREA",
    country == "SLOVAK REPUBLIC" ~ "SLOVAKIA",
    country == "SYRIAN ARAB REPUBLIC" ~ "SYRIA",
    country == "YEMEN, REP." ~ "YEMEN",
    country == "VENEZUELA, RB" ~ "VENEZUELA",
    country == "TURKIYE" ~ "TURKEY",
    TRUE ~ country # Mantener los demás sin cambios
  ))


# Convert to numeric Corruption Perception Index$date
`Corruption Perception Index`$date <- as.numeric(`Corruption Perception Index`$date)

# Merge the indicator into data_filtered
data_filtered <- data_filtered %>%
  left_join(`Corruption Perception Index`, by = c("date", "country"))











###############################################################################
# 9. ADD COLUMN CORRESPONDING TO A MANUAL GBD INDICATOR
###############################################################################

# INPUT
"Disability-Adjusted Life Years (DALYs) per 100,000 individuals from all causes" <-
  read.csv("~/mentalHealth/data/indicators/GBD/Disability-Adjusted Life Years (DALYs) per 100,000 individuals from all causes.csv")

# Filter DALYs only
`Disability-Adjusted Life Years (DALYs) per 100,000 individuals from all causes` <- 
  `Disability-Adjusted Life Years (DALYs) per 100,000 individuals from all causes`%>% filter(measure_name != "Deaths")


# Filter only DALYs rate
`Disability-Adjusted Life Years (DALYs) per 100,000 individuals from all causes` <- 
  `Disability-Adjusted Life Years (DALYs) per 100,000 individuals from all causes`%>% filter(metric_name == "Rate")


# Rename some columns
colnames(`Disability-Adjusted Life Years (DALYs) per 100,000 individuals from all causes`)[colnames(`Disability-Adjusted Life Years (DALYs) per 100,000 individuals from all causes`) == "location_name"] <- "country"
colnames(`Disability-Adjusted Life Years (DALYs) per 100,000 individuals from all causes`)[colnames(`Disability-Adjusted Life Years (DALYs) per 100,000 individuals from all causes`) == "year"] <- "date"


# Extract only important columns
`Disability-Adjusted Life Years (DALYs) per 100,000 individuals from all causes` <- 
  `Disability-Adjusted Life Years (DALYs) per 100,000 individuals from all causes` %>% select(date, val, country)

# Normalize the country names
`Disability-Adjusted Life Years (DALYs) per 100,000 individuals from all causes`$country <- 
  toupper(`Disability-Adjusted Life Years (DALYs) per 100,000 individuals from all causes`$country)


# Check different country names from data_filtered
setdiff(data_filtered$country, `Disability-Adjusted Life Years (DALYs) per 100,000 individuals from all causes`$country)

# Change country names in DALYs dataset to match data_filtered$country
country_corrections <- c(
  "UNITED STATES OF AMERICA" = "UNITED STATES",
  "UNITED KINGDOM OF GREAT BRITAIN AND NORTHERN IRELAND" = "UNITED KINGDOM",
  "CZECH REPUBLIC" = "CZECHIA",
  "RUSSIAN FEDERATION" = "RUSSIA",
  "ISLAMIC REPUBLIC OF IRAN" = "IRAN",
  "UNITED REPUBLIC OF TANZANIA" = "TANZANIA",
  "BOLIVARIAN REPUBLIC OF VENEZUELA" = "VENEZUELA",
  "CÔTE D'IVOIRE" = "COTE D'IVOIRE",
  "REPUBLIC OF KOREA" = "SOUTH KOREA",
  "SOCIALIST REPUBLIC OF VIET NAM" = "VIETNAM",
  "SYRIAN ARAB REPUBLIC" = "SYRIA",
  "REPUBLIC OF MOLDOVA" = "MOLDOVA",
  "PLURINATIONAL STATE OF BOLIVIA" = "BOLIVIA",
  "KOSOVO" = "KOSOVO" # Si Kosovo no está en los datos, no es necesario este cambio
)

# Reemplazar nombres de países en la columna "country"
`Disability-Adjusted Life Years (DALYs) per 100,000 individuals from all causes` <- 
  `Disability-Adjusted Life Years (DALYs) per 100,000 individuals from all causes` %>%
  mutate(country = recode(country, !!!country_corrections))



# Renam val column as the indicator name
colnames(`Disability-Adjusted Life Years (DALYs) per 100,000 individuals from all causes`)[colnames(`Disability-Adjusted Life Years (DALYs) per 100,000 individuals from all causes`) == "val"] <- 
  "Disability-Adjusted Life Years (DALYs) per 100,000 individuals from all causes"


# Merge the indicator into data_filtered
data_filtered <- data_filtered %>%
  left_join(`Disability-Adjusted Life Years (DALYs) per 100,000 individuals from all causes`, by = c("date", "country"))






###############################################################################
# 10. ADD COLUMN CORRESPONDING TO THE TOTAL POPULATION  (WB) OF EACH COUNTRY
###############################################################################

# Input indicator
pop_indicator <- wb_data(indicator = "SP.POP.TOTL")

# Normalize country names in pop_indicator
pop_indicator$country <- toupper(pop_indicator$country)

# Identify differences in country names from data_filtered to pop_indicator
setdiff(data_filtered$country, pop_indicator$country)

# Change the country names in data_filtered to match pop_indicator$country
data_filtered <- data_filtered %>%
  mutate(country = recode(country,
                          "EGYPT" = "EGYPT, ARAB REP.",
                          "RUSSIA" = "RUSSIAN FEDERATION",
                          "IRAN" = "IRAN, ISLAMIC REP.",
                          "TURKEY" = "TURKIYE",
                          "VENEZUELA" = "VENEZUELA, RB",
                          "SLOVAKIA" = "SLOVAK REPUBLIC",
                          "SOUTH KOREA" = "KOREA, REP.",
                          "VIETNAM" = "VIET NAM",
                          "SYRIA" = "SYRIAN ARAB REPUBLIC",
                          "YEMEN" = "YEMEN, REP.",
                          "PALESTINE" = "WEST BANK AND GAZA"
  ))


# Rename the column of the indicator
colnames(pop_indicator)[colnames(pop_indicator) == "SP.POP.TOTL"] <- "Population, total"


# Merge pop_indicator data with data_filtered by $country and $date
data_filtered <- data_filtered %>%
  left_join(pop_indicator %>% select(country, date, `Population, total`), 
            by = c("country", "date"))


# Eliminate data_filtered$Code column
data_filtered$Code <- NULL









###############################################################################
# 11. ADD COLUMN CORRESPONDING TO THE TOTAL AREA  (WB) OF EACH COUNTRY
###############################################################################

# Input indicator
land_area <- wb_data(indicator = "AG.LND.TOTL.K2")


# Normalize country names in land_area
land_area$country <- toupper(land_area$country)

# Identify differences in country names from data_filtered to pop_indicator
setdiff(data_filtered$country, land_area$country)


# Rename the column of the indicator
colnames(land_area)[colnames(land_area) == "AG.LND.TOTL.K2"] <- "Land area (sq. km)"


# Merge land_area data with data_filtered by $country and $date
data_filtered <- data_filtered %>%
  left_join(land_area %>% select(country, date, `Land area (sq. km)`), 
            by = c("country", "date"))








###############################################################################
# 12. ADD BIRTH, DEATH RATE AND MPI/head TO EACH COUNTRY AND YEAR FROM WB
############################################################################### 

# Input indicator
"Birth rate, crude (per 1,000 people)" <- wb_data(indicator = "SP.DYN.CBRT.IN")
"Death rate, crude (per 1,000 people)" <- wb_data(indicator = "SP.DYN.CDRT.IN")
"Multidimensional poverty headcount ratio (World Bank) (% of population)" <- wb_data(indicator = "SI.POV.MPWB")
"Population ages 15-64, total" <- wb_data(indicator = "SP.POP.1564.TO")
"Population ages 65 and above (% of total population)" <- wb_data(indicator = "SP.POP.65UP.TO.ZS")



# Normalize country names in DFs
`Birth rate, crude (per 1,000 people)`$country <- toupper(`Birth rate, crude (per 1,000 people)`$country)

`Death rate, crude (per 1,000 people)`$country <- toupper(`Death rate, crude (per 1,000 people)`$country)

`Multidimensional poverty headcount ratio (World Bank) (% of population)`$country <- 
  toupper(`Multidimensional poverty headcount ratio (World Bank) (% of population)`$country)

`Population ages 15-64, total`$country <- 
  toupper(`Population ages 15-64, total`$country)

`Population ages 65 and above (% of total population)`$country <- 
  toupper(`Population ages 65 and above (% of total population)`$country)



# Identify differences in country names from data_filtered to pop_indicator
setdiff(data_filtered$country, `Birth rate, crude (per 1,000 people)`$country)
setdiff(data_filtered$country, `Death rate, crude (per 1,000 people)`$country)
setdiff(data_filtered$country, `Multidimensional poverty headcount ratio (World Bank) (% of population)`$country)
setdiff(data_filtered$country, `Population ages 15-64, total`$country)
setdiff(data_filtered$country, `Population ages 65 and above (% of total population)`$country)




# Rename the column of the indicator
colnames(`Birth rate, crude (per 1,000 people)`)[colnames(`Birth rate, crude (per 1,000 people)`) == "SP.DYN.CBRT.IN"] <- "Birth rate, crude (per 1,000 people)"
colnames(`Death rate, crude (per 1,000 people)`)[colnames(`Death rate, crude (per 1,000 people)`) == "SP.DYN.CDRT.IN"] <- "Death rate, crude (per 1,000 people)"
colnames(`Multidimensional poverty headcount ratio (World Bank) (% of population)`)[colnames(`Multidimensional poverty headcount ratio (World Bank) (% of population)`) == "SI.POV.MPWB"] <- "Multidimensional poverty headcount ratio (World Bank) (% of population)"
colnames(`Population ages 15-64, total`)[colnames(`Population ages 15-64, total`) == "SP.POP.1564.TO"] <- "Population ages 15-64, total"
colnames(`Population ages 65 and above (% of total population)`)[colnames(`Population ages 65 and above (% of total population)`) == "SP.POP.65UP.TO.ZS"] <- "Population ages 65 and above (% of total population)"


# Merge land_area data with data_filtered by $country and $date
data_filtered <- data_filtered %>%
  left_join(`Birth rate, crude (per 1,000 people)` %>% select(country, date, `Birth rate, crude (per 1,000 people)`), 
            by = c("country", "date"))

data_filtered <- data_filtered %>%
  left_join(`Death rate, crude (per 1,000 people)` %>% select(country, date, `Death rate, crude (per 1,000 people)`), 
            by = c("country", "date"))

data_filtered <- data_filtered %>%
  left_join(`Multidimensional poverty headcount ratio (World Bank) (% of population)` %>% select(country, date, `Multidimensional poverty headcount ratio (World Bank) (% of population)`), 
            by = c("country", "date"))

data_filtered <- data_filtered %>%
  left_join(`Population ages 15-64, total` %>% select(country, date, `Population ages 15-64, total`), 
            by = c("country", "date"))

data_filtered <- data_filtered %>%
  left_join(`Population ages 65 and above (% of total population)` %>% select(country, date, `Population ages 65 and above (% of total population)`), 
            by = c("country", "date"))






###############################################################################
# 13. EXTRACT AND MERGE GBD MANUAL INDICATORS OF DALYs  AND PREVALENCES ON MENTAL DISORDERS
############################################################################### 

# Input dataset
IHME <- read.csv("/home/davidtdep/mentalHealth/data/indicators/IHME/IHME-GBD_2021_DATA-df7c11ea-1.csv")

IHME_mod <- IHME %>%
  # Reemplazar el texto largo por simplemente "DALYs"
  mutate(measure_name = ifelse(measure_name == "DALYs (Disability-Adjusted Life Years)", 
                               "DALYs", measure_name),
         # Crear los nombres de columna en el formato deseado
         cause_measure = paste0(cause_name, " (", measure_name, ")")) %>%
  select(year, location_name, cause_measure, val)

IHME_wide <- IHME_mod %>%
  pivot_wider(
    names_from = cause_measure,
    values_from = val
  )

# Change the name of some columns
colnames(IHME_wide)[colnames(IHME_wide) == "year"] <- "date"
colnames(IHME_wide)[colnames(IHME_wide) == "location_name"] <- "country"

# Toupper country names
IHME_wide$country <- toupper(IHME_wide$country)

# Setdiff 
setdiff(data_filtered$country, IHME_wide$country)

# Change some country names in IHME_wide to match data_filtered$country
IHME_wide <- IHME_wide %>%
  mutate(country = recode(country,
                          "UNITED STATES OF AMERICA" = "UNITED STATES",
                          "EGYPT" = "EGYPT, ARAB REP.",
                          "IRAN (ISLAMIC REPUBLIC OF)" = "IRAN, ISLAMIC REP.",
                          "UNITED REPUBLIC OF TANZANIA" = "TANZANIA",
                          "TÜRKIYE" = "TURKIYE",
                          "VENEZUELA (BOLIVARIAN REPUBLIC OF)" = "VENEZUELA, RB",
                          "SLOVAKIA" = "SLOVAK REPUBLIC",
                          "CÔTE D'IVOIRE" = "COTE D'IVOIRE",
                          "REPUBLIC OF KOREA" = "KOREA, REP.",
                          "REPUBLIC OF MOLDOVA" = "MOLDOVA",
                          "BOLIVIA (PLURINATIONAL STATE OF)" = "BOLIVIA",
                          "YEMEN" = "YEMEN, REP.",
                          "PALESTINE" = "WEST BANK AND GAZA",
                          "KOSOVO" = "KOSOVO"  # Este ya coincide, pero se incluye por claridad
  ))


# Merge into data_filtered by year and country
data_filtered <- data_filtered %>%
  left_join(IHME_wide, by = c("date", "country"))









###############################################################################
# 14. EXTRACT AND MERGE MANUALLY DOWNLOADED HDI INDEX
############################################################################### 

# input the dataset
HDI <- read_excel("~/mentalHealth/data/indicators/HDI.xlsx")

# rename some columns
colnames(HDI)[colnames(HDI) == "year"] <- "date"
colnames(HDI)[colnames(HDI) == "value"] <- "Human Development Index"

# Normalize country names
HDI$country <- 
  toupper(HDI$country)

# Identify country names differences
setdiff(data_filtered$country, HDI$country)

# Replace some country names in HDI to match data_filtered
HDI$country <- dplyr::recode(HDI$country,
                             "EGYPT"                                = "EGYPT, ARAB REP.",
                             "IRAN (ISLAMIC REPUBLIC OF)"          = "IRAN, ISLAMIC REP.",
                             "PUERTO RICO"                          = "PUERTO RICO",  # No hay en HDI, puedes omitirlo o agregarlo manualmente si tienes los datos
                             "TANZANIA (UNITED REPUBLIC OF)"       = "TANZANIA",
                             "TURKEY"                               = "TURKIYE",
                             "VENEZUELA (BOLIVARIAN REPUBLIC OF)"  = "VENEZUELA, RB",
                             "SLOVAKIA"                             = "SLOVAK REPUBLIC",
                             "BERMUDA"                              = "BERMUDA",  # No está en HDI; puedes omitir o agregar si tienes datos
                             "CÔTE D'IVOIRE"                        = "COTE D'IVOIRE",
                             "KOREA (REPUBLIC OF)"                 = "KOREA, REP.",
                             "MOLDOVA (REPUBLIC OF)"               = "MOLDOVA",
                             "BOLIVIA (PLURINATIONAL STATE OF)"    = "BOLIVIA",
                             "YEMEN"                                = "YEMEN, REP.",
                             "PALESTINE, STATE OF"                 = "WEST BANK AND GAZA",
                             "KOSOVO"                               = "KOSOVO"  # No está en HDI, deberías añadirlo si tienes datos
)


# Set only neccesary columns
HDI <- HDI[, c("date", "country", "Human Development Index")]

HDI$date <- as.numeric(HDI$date)

# Merge into data_filtered by year and country
data_filtered <- data_filtered %>%
  left_join(HDI %>% select(country, date, `Human Development Index`), 
            by = c("country", "date"))







###############################################################################
# 15. Group data_filtered by date and region
###############################################################################

# Eliminate some columns unnecesary from data_filtered
data_filtered$`share-of-people-who-say-they-are-happy__821407-annotations` <- NULL

# Eliminate some rows without documenttype registration
data_filtered <- data_filtered %>% 
  filter(!is.na(DT))

# Clean environment
#rm(list = setdiff(ls(), c("data", "data_filtered", "data_original"))); gc()


# Rename some columns from data_filtered
data_filtered <- data_filtered %>%
  rename(
    "The Universal Health Coverage (UHC) Service Coverage Index" = "universal-health-coverage-index__uhc_service_coverage_index__sdg_3_8_1",
    "Child mortality rate" = "child-mortality-igme__obs_value__indicator_under_five_mortality_rate__sex_total__wealth_quintile_total__unit_of_measure_deaths_per_100_live_births",
    "Life expectancy of women" = "life-expectancy-of-women-vs-life-expectancy-of-men__life_expectancy__sex_female__age_0__variant_estimates",
    "Life expectancy of men" = "life-expectancy-of-women-vs-life-expectancy-of-men__life_expectancy__sex_male__age_0__variant_estimates",
    "Life expectancy both sexes" = "life-expectancy-of-women-vs-life-expectancy-of-men__population__sex_all__age_all__variant_estimates",
    "Lifespan inequality: Gini coefficient in women" = "gini-coefficient-of-lifespan-inequality-in-females__life_expectancy_gini__sex_female",
    "Lifespan inequality: Gini coefficient in men" = "gini-coefficient-of-lifespan-inequality-in-males__life_expectancy_gini__sex_male",
    "Multidimensional Poverty Index (MPI)" = "multidimensional-poverty-index-mpi__mpi__area_national__flavor_current_margin_estimate",
    "Share of population with no formal education" = "share-of-population-15-years-and-older-with-no-education__mf_youth_and_adults__15_64_years__percentage_of_no_education",
    "Average years of schooling" = "mean-years-of-schooling-long-run__mf_youth_and_adults__15_64_years__average_years_of_education",
    "Self-reported life satisfaction" = "happiness-cantril-ladder__cantril_ladder_score",
    "Share of people who say they are happy" = "share-of-people-who-say-they-are-happy__happy",
    "Income inequality: Atkinson index" = "income-inequality-atkinson-index-undp__ineq_inc",
    "Human rights index" = "human-rights-index-vdem__civ_libs_vdem__estimate_best__aggregate_method_average",
    "Private civil liberties index" = "private-civil-liberties-index__priv_libs_vdem__estimate_best__aggregate_method_average",
    "LGBT+ legal equality index" = "lgbt-legal-equality-index__ei_legal",
    "Percentage of territory effectively controlled by government" = "percentage-of-territory-controlled-by-government__terr_contr_vdem__estimate_best__aggregate_method_average",
    "Rigorous and impartial public administration index" = "rigorous-and-impartial-public-administration-index__public_admin_vdem__estimate_best__aggregate_method_average",
    "State capacity index" = "state-capacity-index__capacity",
    "Functioning government index" = "functioning-government-index-eiu__funct_gov_eiu",
    "Political corruption index" = "political-corruption-index__corruption_vdem__estimate_best__aggregate_method_average",
    "Homicide rate" = "homicide-rate-unodc__value__category_total__sex_total__age_total__unit_of_measurement_rate_per_100_000_population",
    "Share of population living in extreme poverty" = "Share-of-population-living-in-extreme-poverty"
  )



indicators_weighted <- c(
  "Research and development expenditure (% of GDP)",
  "GDP per capita (current US$)",
  "Nurses and midwives (per 1,000 people)",
  "Physicians (per 1,000 people)",
  "Current health expenditure (% of GDP)",
  "Out-of-pocket expenditure (% of current health expenditure)",
  "Death rate, crude (per 1,000 people).y",
  "Life expectancy at birth, total (years)",
  "Population ages 65 and above (% of total population)",
  "Government expenditures on mental health as a percentage of total government expenditures on health (%)",
  "Life expectancy of women",
  "Life expectancy of men",
  "Life expectancy both sexes",
  "Mental hospital admissions (per 100,000)",
  "Outpatient visits (per 100,000)",
  "Mental health outpatient facilities (per 100,000)",
  "Mental health day treatment facilities (per 100,000)",
  "Mental health units in general hospitals admissions (per 100,000)",
  "Psychiatrists working in mental health sector (per 100,000)",
  "Nurses working in mental health sector (per 100,000)",
  "Social workers working in mental health sector (per 100,000)",
  "Beds for mental health in general hospitals (per 100,000)",
  "Beds in mental hospitals (per 100,000)",
  "Mental health units in general hospitals (per 100,000)",
  "Psychologists working in mental health sector (per 100,000)",
  "Beds in community residential facilities (per 100,000)",
  "Share of population living in extreme poverty",
  "Share of people who say they are happy",
  "Average years of schooling",
  "Literacy rate, youth total (% of people ages 15-24)",
  "Literacy rate, adult total (% of people ages 15 and above)",
  "The Universal Health Coverage (UHC) Service Coverage Index",
  "Homicide rate",
  "`Corruption Perception Index`",
  "Disability-Adjusted Life Years (DALYs) per 100,000 individuals from all causes",
  "Human Development Index",
  "Human Development Index",                                                                                               
  "Schizophrenia (DALYs)",                                                                                                 
  "Bipolar disorder (DALYs)",                                                                                              
  "Anxiety disorders (DALYs)",                                                                                             
  "Eating disorders (DALYs)",                                                                                              
  "Schizophrenia (Prevalence)",                                                                                            
  "Anxiety disorders (Prevalence)",                                                                                        
  "Eating disorders (Prevalence)",                                                                                         
  "Bipolar disorder (Prevalence)" 
)

indicators_summed <- c(
  "Charges for the use of intellectual property, payments (BoP, current US$)",
  "Population, total",
  "Deaths"
)

indicators_mean <- c(
  "Gini index",
  "Self-reported life satisfaction",
  "Income inequality: Atkinson index",
  "Human rights index",
  "Private civil liberties index",
  "LGBT+ legal equality index",
  "Rigorous and impartial public administration index",
  "State capacity index",
  "Functioning government index",
  "Political corruption index"
)

indicators_weighted_area <- c(
  "Percentage of territory effectively controlled by government"
  # Group by data_filtered$`Land area (sq. km)`
)







# Función para media ponderada
weighted_mean_min <- function(x, w, min_obs = 3){
  if(sum(!is.na(x)) >= min_obs){
    return(weighted.mean(x, w, na.rm = TRUE))
  } else{
    return(NA_real_)
  }
}

# Función para media simple
mean_min <- function(x, min_obs = 3){
  if(sum(!is.na(x)) >= min_obs){
    return(mean(x, na.rm = TRUE))
  } else{
    return(NA_real_)
  }
}

# Función para mediana
median_min <- function(x, min_obs = 3){
  if(sum(!is.na(x)) >= min_obs){
    return(median(x, na.rm = TRUE))
  } else{
    return(NA_real_)
  }
}

# REEMPLAZA tu función actual por esta que colapsa a un único valor
# (razón de sumas). Si prefieres la media de la razón, ver ejemplo más abajo.
normalize_indicator <- function(numerator, denominator, min_obs = 3) {
  # Filtramos casos con ambos valores no nulos:
  valid_idx <- !is.na(numerator) & !is.na(denominator)
  
  # Exigimos un mínimo de observaciones válidas
  if (sum(valid_idx) >= min_obs) {
    # Razón de sumas (sum(numerator)/sum(denominator)):
    sum_numer <- sum(numerator[valid_idx], na.rm = TRUE)
    sum_den   <- sum(denominator[valid_idx], na.rm = TRUE)
    
    # Evitamos división por cero si el denominador resultó 0
    if (sum_den == 0) {
      return(NA_real_)
    } else {
      return(sum_numer / sum_den)
    }
  } else {
    return(NA_real_)
  }
}



# Agrupación final por región y año
df_region_year <- data_filtered %>%
  ungroup() %>%           # siempre ungroup() por si viene con otros agrupamientos
  group_by(region, date) %>%
  summarise(
    publications = n(),
    citations = sum(TC, na.rm = TRUE),
    h_index_median = median_min(Índice.H),
    
    # Indicadores ponderados (mínimo 3 observaciones)
    across(all_of(indicators_weighted), 
           ~ weighted_mean_min(.x, `Population, total`), 
           .names = "{.col}"),
    
    # Indicadores ponderados por superficie territorial (mínimo 3 observaciones)
    across(all_of(indicators_weighted_area), 
           ~ weighted_mean_min(.x, `Land area (sq. km)`), 
           .names = "{.col}"),
    
    # Indicadores sumados (sin criterio mínimo)
    across(all_of(indicators_summed), 
           sum, na.rm = TRUE, 
           .names = "{.col}"),
    
    # Indicadores con media simple (mínimo 3 observaciones)
    across(all_of(indicators_mean), 
           ~ mean_min(.x), 
           .names = "{.col}"),
    
    # Indicadores normalizados
    `Child mortality rate` = normalize_indicator(
      `Child mortality rate`, 
      `Birth rate, crude (per 1,000 people)`
    ) * 1000,
    
    `Lifespan inequality: Gini coefficient in women` = normalize_indicator(
      `Lifespan inequality: Gini coefficient in women`, 
      `Death rate, crude (per 1,000 people).y`
    ),
    
    `Lifespan inequality: Gini coefficient in men` = normalize_indicator(
      `Lifespan inequality: Gini coefficient in men`, 
      `Death rate, crude (per 1,000 people).y`
    ),
    
    `Multidimensional Poverty Index (MPI)` = normalize_indicator(
      `Multidimensional Poverty Index (MPI)`, 
      `Multidimensional poverty headcount ratio (World Bank) (% of population)`
    ),
    
    `Share of population with no formal education` = normalize_indicator(
      `Share of population with no formal education`, 
      `Population ages 15-64, total`
    ),
    .groups = "drop"  # para que devuelva un dataframe sin agrupamiento
  )









###############################################################################
# 16. Group data_filtered by date and income_group
###############################################################################

# Agrupación final por income_level y año
df_income_year <- data_filtered %>%
  ungroup() %>%  # por si hubiera algún grouping previo
  group_by(income_level, date) %>%
  summarise(
    publications = n(),
    citations = sum(TC, na.rm = TRUE),
    h_index_median = median_min(`Índice H`),
    
    # Indicadores ponderados (mínimo 3 observaciones)
    across(all_of(indicators_weighted), 
           ~ weighted_mean_min(.x, `Population, total`), 
           .names = "{.col}"),
    
    # Indicadores ponderados por superficie territorial (mínimo 3 observaciones)
    across(all_of(indicators_weighted_area), 
           ~ weighted_mean_min(.x, `Land area (sq. km)`), 
           .names = "{.col}"),
    
    # Indicadores sumados (sin criterio mínimo)
    across(all_of(indicators_summed), 
           sum, na.rm = TRUE, 
           .names = "{.col}"),
    
    # Indicadores con media simple (mínimo 3 observaciones)
    across(all_of(indicators_mean), 
           ~ mean_min(.x), 
           .names = "{.col}"),
    
    # Indicadores normalizados
    `childChild mortality rate` = normalize_indicator(
      `Child mortality rate`, 
      `Birth rate, crude (per 1,000 people)`
    ) * 1000,
    
    `Lifespan inequality: Gini coefficient in women` = normalize_indicator(
      `Lifespan inequality: Gini coefficient in women`, 
      `Death rate, crude (per 1,000 people).y`
    ),
    
    `Lifespan inequality: Gini coefficient in men` = normalize_indicator(
      `Lifespan inequality: Gini coefficient in men`, 
      `Death rate, crude (per 1,000 people).y`
    ),
    
    `Multidimensional Poverty Index (MPI)` = normalize_indicator(
      `Multidimensional Poverty Index (MPI)`, 
      `Multidimensional poverty headcount ratio (World Bank) (% of population)`
    ),
    
    `Share of population with no formal education` = normalize_indicator(
      `Share of population with no formal education`, 
      `Population ages 15-64, total`
    ),
    .groups = "drop"
  )












###############################################################################
# 18. REGRESSION ANALYSIS BY REGION
###############################################################################



########### Grouping indicators

# Clean environment
#rm(list = setdiff(ls(), c("data", "data_filtered", "data_original", "df_region_year"))); gc()

economy.development.education <- c(
  "Current health expenditure (% of GDP)",
  "GDP per capita (current US$)",
  "Human Development Index",
  "Out-of-pocket expenditure (% of current health expenditure)",
  "Research and development expenditure (% of GDP)",
  "Charges for the use of intellectual property, payments (BoP, current US$",
  "Average years of schooling",
  "Literacy rate, adult total (% of people ages 15 and above)",
  "Literacy rate, youth total (% of people ages 15-24)",
  "Share of population with no formal education"
)

IDs <- LETTERS[1:length(economy.development.education)]

economy.development.education <- data.frame(
  ID = IDs,
  Indicator = economy.development.education,
  Role = c(
    "i",
    "i",
    "i",
    "i",
    "i",
    "i",
    "i",
    "i",
    "i",
    "i"
  )
)


general.health <- c(
  "Disability-Adjusted Life Years (DALYs)",
  "Homicide rate",
  "Life expectancy at birth, total (years)",
  "Life expectancy both sexes",
  "Life expectancy of men",
  "Life expectancy of women",
  "Nurses and midwives (per 1,000 people)",
  "Physicians (per 1,000 people)",
  "The Universal Health Coverage (UHC) Service Coverage Index",
  "Child mortality rate",
  "Deaths"
)

IDs <- LETTERS[1:length(general.health)]

general.health <- data.frame(
  ID = IDs,
  Indicator = general.health,
  Role = c(
    "d",
    "d",
    "d",
    "d",
    "d",
    "d",
    "i",
    "i",
    "d",
    "d",
    "d"
  )
)



mental.health.well.being <- c(
  "Anxiety disorders (DALYs)",
  "Anxiety disorders (Prevalence)",
  "Beds for mental health in general hospitals (per 100,000)",
  "Beds in community residential facilities (per 100,000)",
  "Beds in mental hospitals (per 100,000)",
  "Bipolar disorder (DALYs)",
  "Bipolar disorder (Prevalence)",
  "Eating disorders (DALYs)",
  "Eating disorders (Prevalence)",
  "Government expenditures on mental health (% of health expenditures)",
  "Mental health day treatment facilities (per 100,000)",
  "Mental health outpatient facilities (per 100,000)",
  "Mental health units in general hospitals (per 100,000)",
  "Mental health units in general hospitals admissions (per 100,000)",
  "Mental hospital admissions (per 100,000)",
  "Nurses in mental health sector (per 100,000)",
  "Outpatient visits (per 100,000)",
  "Psychiatrists in mental health sector (per 100,000)",
  "Psychologists in mental health sector (per 100,000)",
  "Schizophrenia (DALYs)",
  "Schizophrenia (Prevalence)",
  "Social workers in mental health sector (per 100,000)",
  "Self-reported life satisfaction",
  "Share of people who say they are happy"
)

IDs <- LETTERS[1:length(mental.health.well.being)]

mental.health.well.being <- data.frame(
  ID = IDs,
  Indicator = mental.health.well.being,
  Role = c(
    "d",
    "d",
    "d",
    "d",
    "d",
    "d",
    "d",
    "d",
    "d",
    "i",
    "d",
    "d",
    "d",
    "d",
    "d",
    "i",
    "d",
    "i",
    "i",
    "d",
    "d",
    "d",
    "d",
    "d"
  )
)


inequality.poverty <- c(
  "Share of population living in extreme poverty",
  "Gini index",
  "Income inequality: Atkinson index",
  "Lifespan inequality: Gini coefficient in men",
  "Lifespan inequality: Gini coefficient in women",
  "Multidimensional Poverty Index (MPI)"
)

IDs <- LETTERS[1:length(inequality.poverty)]

inequality.poverty <- data.frame(
  ID = IDs,
  Indicator = inequality.poverty,
  Role = c(
    "i",
    "i",
    "i",
    "i",
    "i",
    "i"
  )
)


governance <- c(
  "Functioning government index",
  "Human rights index",
  "LGBT+ legal equality index",
  "Political corruption index",
  "Private civil liberties index",
  "Rigorous and impartial public administration index",
  "State capacity index",
  "Corruption Perception Index",
  "Percentage of territory effectively controlled by government"
)

IDs <- LETTERS[1:length(governance)]

governance <- data.frame(
  ID = IDs,
  Indicator = governance,
  Role = c(
    "i",
    "i",
    "i",
    "i",
    "i",
    "i",
    "i",
    "i",
    "i"
  )
)





######
# REGRESSION MODELS
#####


extract_model_info <- function(model) {
  summary_model <- summary(model)
  coef <- summary_model$coefficients
  fstat <- summary_model$fstatistic
  p_value_f <- pf(fstat[1], fstat[2], fstat[3], lower.tail = FALSE)
  
  data.frame(
    beta_1 = coef[2, 1],
    intercept = coef[1, 1],
    p_value = coef[2, 4],
    std_error_beta1 = coef[2, 2],
    residual_std_error = summary_model$sigma,
    t_value = coef[2, 3],
    r_squared = summary_model$r.squared,
    adjusted_r_squared = summary_model$adj.r.squared,
    f_statistic = fstat[1],
    p_value_f = p_value_f,
    DF_residual = summary_model$df[2]
  )
}

# Lista de dataframes de indicadores
df_list <- list(
  economy.development.education = economy.development.education,
  general.health = general.health,
  mental.health.well.being = mental.health.well.being,
  inequality.poverty = inequality.poverty,
  governance = governance
)

# Vector de variables cienciométricas
scientometric_vars <- c("publications", "citations", "h_index_median")

for (sciento_var in scientometric_vars) {
  
  for (df_name in names(df_list)) {
    indicators_df <- df_list[[df_name]]
    
    # DataFrame para acumular resultados
    results <- data.frame()
    
    # Extraer regiones únicas
    regiones <- unique(df_region_year$region)
    
    # Loop por región
    for (reg in regiones) {
      
      df_subset <- subset(df_region_year, region == reg)
      
      for (row in 1:nrow(indicators_df)) {
        
        indicator_name <- indicators_df$Indicator[row]
        role <- indicators_df$Role[row]
        indicator_id <- indicators_df$ID[row]
        
        if (!(indicator_name %in% colnames(df_subset))) next
        
        if (role == "d") {
          formula <- as.formula(sprintf("`%s` ~ `%s`", indicator_name, sciento_var))
        } else if (role == "i") {
          formula <- as.formula(sprintf("`%s` ~ `%s`", sciento_var, indicator_name))
        } else {
          next
        }
        
        # Inicializar fila vacía con NA para todos los campos esperados
        model_info <- data.frame(
          beta_1 = NA, beta_1_standardized = NA, intercept = NA,
          p_value = NA, std_error_beta1 = NA, residual_std_error = NA,
          t_value = NA, r_squared = NA, adjusted_r_squared = NA,
          f_statistic = NA, p_value_f = NA, DF_residual = NA
        )
        
        # Intentar ajustar el modelo si hay suficientes datos
        enough_data <- sum(complete.cases(df_subset[, c(indicator_name, sciento_var)])) >= 3
        
        if (enough_data) {
          # Modelo no estandarizado
          model_raw <- lm(formula, data = df_subset)
          model_info <- extract_model_info(model_raw)
          
          # Modelo estandarizado manual
          df_temp <- df_subset[, c(indicator_name, sciento_var)]
          df_temp <- df_temp[complete.cases(df_temp), ]
          df_temp <- as.data.frame(scale(df_temp))
          colnames(df_temp) <- c("y", "x")
          formula_std <- y ~ x
          model_std <- lm(formula_std, data = df_temp)
          beta_std <- coef(model_std)[2]
          
          model_info$beta_1_standardized <- beta_std
        } else {
          # Si no hay suficientes datos, agregar columna faltante manualmente
          model_info$beta_1_standardized <- NA
        }
        
        # Agregar contexto (siempre)
        model_info$region <- reg
        model_info$ID <- indicator_id
        model_info$indicator <- indicator_name
        model_info$indicator_role <- role
        
        
        # Reordenar columnas
        model_info <- model_info[, c(
          "region", "ID", "indicator", "indicator_role",
          "beta_1", "beta_1_standardized",
          "intercept", "p_value", "std_error_beta1",
          "residual_std_error", "t_value",
          "r_squared", "adjusted_r_squared",
          "f_statistic", "p_value_f", "DF_residual"
        )]
        
        results <- rbind(results, model_info)
      }
    }
    
    # Agregar p_stars
    results$p_stars <- ifelse(
      results$p_value < 0.001, "***",
      ifelse(
        results$p_value < 0.01, "**",
        ifelse(results$p_value < 0.05, "*", NA)
      )
    )
    
    # Insertar 'p_stars' justo después de 'p_value'
    p_val_idx <- which(names(results) == "p_value")
    stars_col <- results["p_stars"]
    results <- results[ , !(names(results) %in% "p_stars")]
    results <- cbind(
      results[ , 1:p_val_idx, drop=FALSE],
      stars_col,
      results[ , (p_val_idx+1):ncol(results), drop=FALSE]
    )
    
    # Guardar resultado final con nombre distintivo
    assign(paste(sciento_var, df_name, sep = "."), results)
  }
}





######
# Heatmap
#####


plot_heatmap_beta <- function(df_result, titulo = NA, fontsize_number = 9) {
  library(pheatmap)
  library(dplyr)
  library(tidyr)
  
  # Etiquetar con * si es indicador independiente
  df <- df_result %>%
    mutate(ID_label = ifelse(indicator_role == "i", paste0(ID, "*"), ID))
  
  # Crear matriz de coeficientes estandarizados
  heat_data <- df %>%
    select(ID_label, region, beta_1_standardized) %>%
    pivot_wider(names_from = region, values_from = beta_1_standardized) %>%
    column_to_rownames("ID_label")
  
  # Crear matriz de significancia (p_stars)
  stars_matrix <- df %>%
    select(ID_label, region, p_stars) %>%
    pivot_wider(names_from = region, values_from = p_stars) %>%
    column_to_rownames("ID_label")
  
  # Eliminar filas vacías
  rows_to_keep <- rowSums(!is.na(heat_data)) > 0
  heat_data <- heat_data[rows_to_keep, ]
  stars_matrix <- stars_matrix[rows_to_keep, ]
  
  # Reemplazar NA por 0 en los coeficientes
  heat_data[is.na(heat_data)] <- 0
  
  # Ordenar por la media de los efectos (descendente)
  heat_data <- heat_data[order(-rowMeans(heat_data, na.rm = TRUE)), ]
  stars_matrix <- stars_matrix[rownames(heat_data), ]
  
  # Limpiar los NA de los asteriscos
  stars_matrix[is.na(stars_matrix)] <- ""
  
  # Graficar heatmap
  pheatmap(
    heat_data,
    cluster_rows = FALSE,
    cluster_cols = TRUE,
    scale = "none",
    display_numbers = stars_matrix,
    number_color = "black",
    fontsize_number = fontsize_number,
    color = colorRampPalette(c("blue", "white", "red"))(100),
    border_color = "0",
    breaks = seq(-1, 1, length.out = 100),
    main = titulo
  )
}


# Cambiando el tamaño del texto de los asteriscos (opcional)
plot_heatmap_beta(publications.governance, 
                  titulo = NA, 
                  fontsize_number = 7)
# save as 215 x 490 px










##############################################################################
# META-ANALYSIS
##############################################################################

# Lista de dataframes originales
dataframes_originales <- list(
  publications.economy.development.education,
  publications.general.health,
  publications.governance,
  publications.inequality.poverty,
  publications.mental.health.well.being
)

# Nombres base de los dataframes
nombres_base <- c(
  "publications.economy.development.education",
  "publications.general.health",
  "publications.governance",
  "publications.inequality.poverty",
  "publications.mental.health.well.being"
)

# Función para asignar estrellas de significancia
asignar_p_stars <- function(p) {
  if (is.na(p)) return(NA)
  else if (p < 0.001) return("***")
  else if (p < 0.01) return("**")
  else if (p < 0.05) return("*")
  else return(NA)
}

# Función para hacer meta-análisis por indicador en un dataframe
hacer_meta_analisis <- function(df) {
  resultados <- lapply(split(df, df$indicator), function(sub_df) {
    if (nrow(sub_df) >= 2) {
      res <- tryCatch({
        meta <- rma(yi = sub_df$beta_1,
                    sei = sub_df$std_error_beta1,
                    method = "REML")
        data.frame(
          indicator = sub_df$indicator[1],
          k = meta$k,
          beta_1_meta = meta$b[1],
          ci_lower = meta$ci.lb,
          ci_upper = meta$ci.ub,
          p_value = meta$pval,
          p_stars = asignar_p_stars(meta$pval),
          tau2 = meta$tau2,
          I2 = meta$I2,
          Q = meta$QE,
          Q_p_value = meta$QEp
        )
      }, error = function(e) {
        data.frame(
          indicator = sub_df$indicator[1],
          k = nrow(sub_df),
          beta_1_meta = NA,
          ci_lower = NA,
          ci_upper = NA,
          p_value = NA,
          p_stars = NA,
          tau2 = NA,
          I2 = NA,
          Q = NA,
          Q_p_value = NA
        )
      })
      return(res)
    } else {
      return(data.frame(
        indicator = sub_df$indicator[1],
        k = nrow(sub_df),
        beta_1_meta = NA,
        ci_lower = NA,
        ci_upper = NA,
        p_value = NA,
        p_stars = NA,
        tau2 = NA,
        I2 = NA,
        Q = NA,
        Q_p_value = NA
      ))
    }
  })
  do.call(rbind, resultados)
}

# Aplicar a cada dataframe y guardar resultados con nuevo nombre
for (i in seq_along(dataframes_originales)) {
  df_meta <- hacer_meta_analisis(dataframes_originales[[i]])
  assign(paste0(nombres_base[i], ".meta.analysis"), df_meta)
}






# Lista con los nombres de los dataframes meta-analysis
nombres_meta <- c(
  "publications.economy.development.education.meta.analysis",
  "publications.general.health.meta.analysis",
  "publications.governance.meta.analysis",
  "publications.inequality.poverty.meta.analysis",
  "publications.mental.health.well.being.meta.analysis"
)

# Cargar y filtrar cada dataframe
df_significativos <- lapply(nombres_meta, function(nombre) {
  df <- get(nombre)
  df_filtrado <- subset(df, !is.na(p_value) & p_value < 0.05)
  df_filtrado$source <- nombre  # Agregar columna con el origen
  return(df_filtrado)
})

# Unir todos los resultados significativos en un solo dataframe
publications.meta.analysis.significant <- do.call(rbind, df_significativos)













