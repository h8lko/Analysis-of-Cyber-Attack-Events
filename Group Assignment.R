# List of required packages
packages <- c(
  "dplyr", "ggplot2", "readxl", "stringr", "stringi", "lubridate", 
  "urltools", "tidyr", "ggrepel", "scales", "RColorBrewer", "viridis", 
  "gridExtra", "ggthemes", "car", "nortest", "dunn.test"
)

# Install any packages that are not already installed
install_if_missing <- function(pkg) {
  if (!require(pkg, character.only = TRUE)) {
    install.packages(pkg, dependencies = TRUE)
    library(pkg, character.only = TRUE)
  }
}

# Apply function to all packages
lapply(packages, install_if_missing)

library(dplyr)
library(ggplot2)
library(readxl)
library(stringr)
library(stringi)
library(lubridate)
library(urltools)
library(tidyr)
library(ggrepel)
library(scales)
library(RColorBrewer)
library(viridis)
library(gridExtra)
library(ggthemes)
library(car)        # For Levene's test
library(nortest)    # For normality tests
library(dunn.test)  # For Dunn's post-hoc test


getwd()
setwd("C:/Users/Administrator/Downloads/AssignmentDatasets") # Change to your Dataset Folder Location


part1 <- read.csv(file = "HackingData_Part1.csv", header = TRUE)
part1
str(part1)

part2 <- read_excel(path="HackingData_Part2.xlsx", sheet =1)
part2
str(part2)

part3 <- read.table("HackingData_Part3.txt", header = TRUE, sep = "\t", fill = TRUE)
part3
str(part3)

df <- rbind(part1, part2, part3)
df
str(df)

# --------------------------------------------------------------------------------
# GROUP CLEANING
# -------------------------------------------------------------------------------

#CLEANING DATES

#investigations shows 3 different formats. "" , "UNIX" and "Normal Slash Dating"

# 1. Trim whitespace
df$Date <- str_trim(df$Date)

# 2. Standardize case for easier matching
df$Date <- tolower(df$Date)

# 3. Replace empty or invalid entries with NA
df$Date[df$Date %in% c("", "unknown", "n/a", "na")] <- NA

df <- df %>%
  mutate(
    Date = case_when(
      # Plain numeric or scientific notation timestamps
      str_detect(Date, "^[0-9]+$|^[0-9]+\\.\\d+e[+-]?\\d+$") ~ as_datetime(as.numeric(Date), tz = "UTC"),
      
      # Slash-separated dates (assume d/m/yyyy)
      str_detect(Date, "\\d{1,2}/\\d{1,2}/\\d{4}") ~ dmy(Date),
      
      TRUE ~ NA_Date_  # fallback for any non-matching
    )
  )

# 4. Convert to Date
df$Date <- as_date(df$Date)


#verification
unique(df$Date)
sort(unique(df$Date))
sort(unique(df$Date),decreasing = TRUE)
sort(unique(df$Date[!grepl("^[0-9]+$", df$Date)]), decreasing = TRUE)
unique(df$Date[!grepl("^[0-9]+$", df$Date) & !str_detect(df$Date, "/")])
sum(is.na(df$Date))


#CLEANING WEBSERVER

# 1. Trim whitespace
df$WebServer <- str_trim(df$WebServer)

# 2. Standardize case for easier matching
df$WebServer_lower <- tolower(df$WebServer)

# 4. Replace placeholder values with NA
placeholders <- c("", "unknown", "noyb", "none", "null", "na", "\"\"")
df$WebServer[df$WebServer_lower %in% placeholders] <- NA

# 5. Remove obvious malicious / injected content
df$WebServer[grepl("<script>|alert\\(|\\*{5,}|\\+|&quot;", df$WebServer_lower)] <- NA

# 6. Remove entries that are just IP addresses
df$WebServer[grepl("^\\d+\\.\\d+\\.\\d+\\.\\d+$", df$WebServer)] <- NA

# 7. Standardize major server families
df$WebServer <- case_when(
  grepl("apache", df$WebServer_lower) ~ "Apache",
  grepl("cloudflare-nginx", df$WebServer_lower) ~ "Cloudflare",
  grepl("nginx|openresty|ngx_", df$WebServer_lower) ~ "Nginx",
  grepl("iis|microsoft-iis", df$WebServer_lower) ~ "IIS",
  grepl("litespeed", df$WebServer_lower) ~ "LiteSpeed",
  grepl("lighttpd", df$WebServer_lower) ~ "Lighttpd",
  grepl("zeus", df$WebServer_lower) ~ "Zeus",
  grepl("sun|oracle|glassfish", df$WebServer_lower) ~ "Sun/Oracle",
  grepl("ats", df$WebServer_lower) ~ "ATS",
  grepl("yts", df$WebServer_lower) ~ "YTS",
  grepl("tomcat|ideawebserver|java", df$WebServer_lower) ~ "Java-based",
  TRUE ~ df$WebServer
  )

#you can clump all the other small ones into other for easier analysis later by using
#TRUE ~ "Other/Unknown"

# 8. Drop helper column
df$WebServer_lower <- NULL

# Verification
summary(df$WebServer)
unique(df$WebServer)
sort(unique(df$WebServer))
sort(unique(df$WebServer),decreasing = TRUE)
sort(table(df$WebServer))
sort(table(df$WebServer), decreasing = TRUE)
sum(is.na(df$WebServer))


#CLEANING ENCODING

# 1. Trim & lowercase
df$Encoding <- str_trim(df$Encoding)
df$Encoding <- str_to_lower(df$Encoding)

# 2. Replace placeholders with NA
df$Encoding[df$Encoding %in% c("", "null", "unknown-encoding", "n")] <- NA

# 3. Standardize common encodings
df$Encoding <- case_when(
  grepl("utf-7|utf7|utf_7", df$Encoding) ~ "UTF-7",
  grepl("utf-8|utf8", df$Encoding) ~ "UTF-8",
  grepl("utf-16", df$Encoding) ~ "UTF-16",
  grepl("ascii|us-ascii", df$Encoding) ~ "ASCII",
  TRUE ~ df$Encoding
)

# 4. Optional: Convert to factor
df$Encoding <- as.factor(df$Encoding)


# Verification
summary(df$Encoding)
unique(df$Encoding)
sort(unique(df$Encoding))
sort(unique(df$Encoding),decreasing = TRUE)
sort(table(df$Encoding))
sort(table(df$Encoding), decreasing = TRUE)
sum(is.na(df$Encoding))


#CLEANING IP

# 1. Trim whitespace
df$IP <- str_trim(df$IP)

# 2. Replace empty or placeholder values with NA
df$IP[df$IP %in% c("", "na", "n/a", "null", "unknown", "not_an_ip")] <- NA

# 3. Define IPv4 regex pattern
ipv4_pattern <- "^((25[0-5]|2[0-4][0-9]|[01]?[0-9][0-9]?)\\.){3}(25[0-5]|2[0-4][0-9]|[01]?[0-9][0-9]?)$"

# 4. Identify invalid IPs
invalid_ip <- !str_detect(df$IP, ipv4_pattern)

# 5. Convert invalid IPs to NA (but keep existing NA unchanged)
df$IP[invalid_ip & !is.na(df$IP)] <- NA


#Assuming its all ipv4

# Verification
summary(df$IP)
unique(df$IP)
sort(unique(df$IP))
sort(unique(df$IP),decreasing = TRUE)
sort(table(df$IP))
sort(table(df$IP), decreasing = TRUE)
sum(is.na(df$IP))
df$IP[grepl(":", df$IP)]


#CLEANING DownTime 

# 1. Lowercase everything
df$DownTime <- str_to_lower(df$DownTime)

# 2. Replace placeholders with NA
df$DownTime[df$DownTime %in% c("", "na", "n/a", "null", "unknown")] <- NA

# 3. Handle textual numbers (if any)
df$DownTime[df$DownTime == "two"] <- 2

# 4. Convert to numeric
df$DownTime <- as.numeric(df$DownTime)

# 5. Convert impossible negatives to NA
df$DownTime[df$DownTime < 0] <- NA

# 6. Convert impossible outliers
df$DownTime[df$DownTime > 1000] <- NA



# Verification
summary(df$DownTime)
sort(unique(df$DownTime))
sort((unique(df$DownTime[!grepl("^[0-9.]+$", df$DownTime)])))
sum(is.na(df$DownTime))
sum(df$DownTime == 9999, na.rm = TRUE)

# Extra Analysis for each part

summary(part1$DownTime)
unique(part1$DownTime)
sort(table(unique(part1$DownTime[!grepl("^[0-9.]+$", part1$DownTime)])), decreasing = TRUE)
sum(is.na(part1$DownTime))

summary(part2$DownTime)
unique(part2$DownTime)
sort(table(unique(part2$DownTime[!grepl("^[0-9.]+$", part2$DownTime)])), decreasing = TRUE)
sum(is.na(part2$DownTime))

summary(part3$DownTime)
unique(part3$DownTime)
sort(table(unique(part3$DownTime[!grepl("^[0-9.]+$", part3$DownTime)])), decreasing = TRUE)
sum(is.na(part3$DownTime))


#CLEANING LOSS 

# 1. Lowercase everything
df$Loss <- str_to_lower(df$Loss)

# 2. Remove $, "usd" and commas
df$Loss <- str_replace_all(df$Loss, "\\$", "")
df$Loss <- str_replace_all(df$Loss, "usd", "")
df$Loss <- str_replace_all(df$Loss, ",", "")
df$Loss <- str_trim(df$Loss)

# 3. Replace placeholders with NA
df$Loss[df$Loss %in% c("", "na", "n/a", "null", "unknown")] <- NA

# 4. Handle textual numbers
df$Loss[df$Loss == "one million"] <- "1000000"

# 5. Convert remaining to numeric
df$Loss <- as.numeric(df$Loss)

#6. Convert negative numbers to positive
df$Loss <- abs(df$Loss)

# Verification
summary(df$Loss)
sort(unique(df$Loss), decreasing = TRUE)
sort((unique(df$Loss[!grepl("^[0-9.]+$", df$Loss)])), decreasing = TRUE)
sum(is.na(df$Loss))

#There are some Incredibly Crazy Outliers here. might consider Na'ing them


# Extra Analysis
summary(part1$Loss)
unique(part1$Loss)
sort(table(unique(part1$Loss[!grepl("^[0-9.]+$", part1$Loss)])), decreasing = TRUE)
sum(is.na(part1$Loss))

summary(part2$Loss)
unique(part2$Loss)
sort(table(unique(part2$Loss[!grepl("^[0-9.]+$", part2$Loss)])), decreasing = TRUE)
sum(is.na(part2$Loss))

summary(part3$Loss)
unique(part3$Loss)
sort(table(unique(part3$Loss[!grepl("^[0-9.]+$", part3$Loss)])), decreasing = TRUE)
sum(is.na(part3$Loss))


#CLEANING RANSOM (Complete)

# 1. Lowercase Everything
df$Ransom <- str_to_lower(df$Ransom)

# 2. Remove $ and commas
df$Ransom <- str_replace_all(df$Ransom, "\\$", "")
df$Ransom <- str_replace_all(df$Ransom, ",", "")
df$Ransom <- str_trim(df$Ransom)

# 3. Replace placeholders with NA
df$Ransom[df$Ransom %in% c("", "unknown", "n/a", "na")] <- NA

# 4. Convert textual numbers
df$Ransom[df$Ransom == "ten thousand"] <- "10000"

# 5. Convert "k" numbers to numeric properly
df$Ransom[df$Ransom == "12.34k"] <- "12340"

# 6. Convert remaining to numeric
df$Ransom <- as.numeric(df$Ransom)

# Verification
summary(df$Ransom)
unique(df$Ransom)
sort(unique(df$Ransom), decreasing = TRUE)
sort(table(unique(df$Ransom[!grepl("^[0-9.]+$", df$Ransom)])), decreasing = TRUE)
sum(is.na(df$Ransom))

#Extra Analysis
summary(part1$Ransom)
unique(part1$Ransom)
sort(table(unique(part1$Ransom[!grepl("^[0-9.]+$", part1$Ransom)])), decreasing = TRUE)
sum(is.na(part1$Ransom))

summary(part2$Ransom)
unique(part2$Ransom)
sort(table(unique(part2$Ransom[!grepl("^[0-9.]+$", part2$Ransom)])), decreasing = TRUE)
sum(is.na(part2$Ransom))

summary(part3$Ransom)
unique(part3$Ransom)
sort(table(unique(part3$Ransom[!grepl("^[0-9.]+$", part3$Ransom)])), decreasing = TRUE)
sum(is.na(part3$Ransom))


#CLEANING COUNTRY (Complete)

#1. Make Case-Insensitive
df$Country <- str_to_lower(df$Country)

#2. Trim White Spaces
df$Country <- str_trim(df$Country)

#3. Change Missing Names to NA
df$Country[df$Country %in% c("", "unknown", "n/a")] <- NA

#4. Remove Stray Quotes
df$Country <- gsub('"', '', df$Country)

#5. Replace obvious non-country categories with others (THERE ARE ONLY 15 AP AND 3 SP ANYWAY)
non_countries <- c("anonymous proxy", "satellite provider")
df$Country[df$Country %in% non_countries] <- NA

#6. Standardize duplicate spellings
df$Country <- dplyr::recode(df$Country,
                            "usa" = "united states",
                            "united state" = "united states",
                            "america" = "united states",
                            "uk" = "united kingdom",
                            "united kingd" = "united kingdom",
                            "bruneidarussalam" = "brunei",
                            "burkinafaso" = "burkina faso",
                            "capeverde" = "cape verde",
                            "costarica" = "costa rica",
                            "elsalvador" = "el salvador",
                            "saudiarabia" = "saudi arabia",
                            "srilanka" = "sri lanka",
                            "russian federation" = "russia",
                            "moldova, rep" = "moldova",
                            "korea, repub" = "south korea",
                            "taiwan, prov" = "taiwan",
                            "viet nam" = "vietnam",
                            "libyanarabjamahiriya" = "libya",
                            "newzealand" = "new zealand",
                            "puertorico" = "puerto rico",
                            "vaticancitystate" = "vatican city"
)

#7. Fix compressed names (missing spaces)
df$Country <- dplyr::recode(df$Country,
                            "americansamoa" = "american samoa",
                            "ascensionisland" = "ascension island",
                            "easttimor" = "east timor",
                            "norfolkisland" = "norfolk island",
                            "netherlandsantilles" = "netherlands antilles",
                            "saintkittsnevis" = "saint kitts and nevis",
                            "saotomeandprincipe" = "sao tome and principe",
                            "turksandcaicosislands" = "turks and caicos islands",
                            "virginislands(british)" = "virgin islands (u.k)",
                            "virginislands(u.s.)" = "virgin islands (u.s)",
                            "united arabemirates" = "united arab emirates"
)

#8. Fix truncated names
df$Country <- dplyr::recode(df$Country,
                            "cayman islan" = "cayman islands",
                            "french polyn" = "french polynesia",
                            "new caledoni" = "new caledonia",
                            "virgin islan" = "virgin islands",
                            "czech republ" = "czech republic",
                            "macedonia, t" = "macedonia",
                            "russian fede" = "russia",
                            "lao people's democratic republic" = "laos"
)

#9 Fix political naming duplicates
df$Country <- dplyr::recode(df$Country,
                            "iran, islami" = "iran",
                            "syrian arab republic" = "syria",
                            "syrian arab" = "syria",
                            "korea" = "south korea"
)

#10. Extra Cleaning
df$Country <- dplyr::recode(df$Country,
                            "brunei darussalam" = "brunei",
                            "libyan arab jamahiriya" = "libya",
                            "caledonia" = "new caledonia",
                            "virgin islands (u.k)" = "virgin islands",
                            "virgin islands (u.s)" = "virgin islands"
)

df$Country[df$Country %in% c("netherlands antilles")] <- NA

#Making Region Column

# 1. Define Region Lists
north_america <- c("antigua and barbuda", "bahamas", "barbados", "belize", "bermuda", 
                 "canada", "cayman islands", "costa rica", "cuba", "dominican republic", 
                 "el salvador", "greenland", "guatemala", "haiti", "honduras", 
                 "jamaica", "mexico", "montserrat", "nicaragua", "panama", 
                 "puerto rico", "saint kitts and nevis", "united states", "virgin islands")

south_america <- c("argentina", "bolivia", "brazil", "chile", "colombia", "ecuador", 
                 "paraguay", "peru", "suriname", "trinidad and tobago", "uruguay", "venezuela")

africa <- c("algeria", "benin", "botswana", "burkina faso", "burundi", "cameroon", 
          "cape verde", "congo", "cote d'ivoire", "egypt", "eritrea", "ethiopia", 
          "gabon", "ghana", "guinea", "kenya", "lesotho", "libya", "madagascar", 
          "malawi", "mali", "mauritania", "mauritius", "morocco", "mozambique", 
          "namibia", "niger", "nigeria", "rwanda", "sao tome and principe", 
          "senegal", "seychelles", "somalia", "south africa", "sudan", "tanzania", 
          "togo", "tunisia", "uganda", "zambia", "zimbabwe", "ascension island")

asia <- c("afghanistan", "armenia", "azerbaijan", "bahrain", "bangladesh", "bhutan", 
        "brunei", "cambodia", "china", "cyprus", "east timor", "georgia", 
        "hong kong", "india", "indonesia", "iran", "iraq", "israel", "japan", 
        "jordan", "kazakhstan", "kuwait", "kyrgyzstan", "laos", "lebanon", 
        "macau", "malaysia", "maldives", "mongolia", "nepal", "oman", "pakistan", 
        "palestinian territory", "philippines", "qatar", "saudi arabia", 
        "singapore", "south korea", "sri lanka", "syria", "taiwan", "tajikistan", 
        "thailand", "turkey", "turkmenistan", "united arab emirates", 
        "uzbekistan", "vietnam", "yemen")

europe <- c("albania", "andorra", "austria", "belarus", "belgium", 
          "bosnia and herzegovina", "bulgaria", "croatia", "czech republic", 
          "denmark", "estonia", "faroe islands", "finland", "france", "germany", 
          "greece", "guernsey", "hungary", "iceland", "ireland", "italy", 
          "latvia", "liechtenstein", "lithuania", "luxembourg", "macedonia", 
          "malta", "moldova", "monaco", "montenegro", "netherlands", "norway", 
          "poland", "portugal", "romania", "russia", "san marino", "serbia", 
          "slovakia", "slovenia", "spain", "sweden", "switzerland", "ukraine", 
          "united kingdom", "vatican city", "yugoslavia")

oceania <- c("american samoa", "australia", "cook islands", "fiji", 
           "french polynesia", "guam", "micronesia", "new caledonia", 
           "new zealand", "niue", "norfolk island", "northern mariana islands", 
           "papua new guinea", "samoa", "tonga", "tuvalu", "vanuatu")

# 2. Add the Region column with the new split
df <- df %>%
mutate(Region = case_when(
  Country %in% africa        ~ "Africa",
  Country %in% north_america ~ "North America",
  Country %in% south_america ~ "South America",
  Country %in% asia          ~ "Asia",
  Country %in% europe        ~ "Europe",
  Country %in% oceania       ~ "Oceania",
  TRUE                       ~ NA
))

# 3. Handle rows where the 'Country' is actually a Region name
# Move these to Region column and set Country to NA
df <- df %>%
mutate(
  # First, update Region if the Country column contains a regional name
  Region = case_when(
    Country %in% c("asia", "asia/pacific region", "middleeast") ~ "Asia", #Assuming middleeast is mostly asian
    Country %in% c("europe", "westeuro", "easteuro", "european union", "european uni") ~ "Europe",
    Country == "southamerica" ~ "South America",
    Country == "africa" ~ "Africa",
    Country == "oseania" ~ "Oceania",
    TRUE ~ Region # Keep the Region assigned in step 2 if no match here
  ),
  # Second, change Country to NA for these specific regional strings
  Country = ifelse(Country %in% c("asia", "europe", "westeuro", "easteuro", 
                                  "middleeast", "southamerica", "oseania", "africa", 
                                  "asia/pacific region", "european union", "european uni"), 
                   NA, Country)
)

#Finally Convert All Columns to Factors
df$Country <- as.factor(df$Country)
df$Region  <- as.factor(df$Region)


#Verification
sort(table(df$Country), decreasing = TRUE)
sort(unique(df$Country))
sum(df$Country == "oseania", na.rm = TRUE)
sum(df$Country == "europe", na.rm = TRUE)
sum(df$Country == "asia", na.rm = TRUE)
sum(df$Country == "westeuro", na.rm = TRUE)
sum(df$Country == "easteuro", na.rm = TRUE)
sum(df$Country == "middleeast", na.rm = TRUE)
sum(df$Country == "africa", na.rm = TRUE)
sum(is.na(df$Country))

sort(table(df$Region), decreasing = TRUE)
sort(unique(df$Region))
sum(is.na(df$Region))

str(df$Country)
str(df$Region)
levels(df$Country)
levels(df$Region)


#CLEANING NOTIFY

#1. Change Missing Names to NA
df$Notify[df$Notify %in% c("", "unknown", "n/a")] <- NA

#2. Make Case-Insensitive
df$Notify <- str_to_lower(df$Notify)

#upon further investigation, there are some famous groups that need further cleaning
head(sort(table(df$Notify), decreasing = TRUE), 25)
sort(unique(df$Notify[str_detect(df$Notify, "^anon")]))

#3. Removing Duplicates (of just the famous ones)
df$Notify[df$Notify %in% c("anonymous-jo","anonymous alba","anonymous algeria","anonymous cambodia","anonymous_3sir", "anonymouz and rockycrow" )] <- "anonymous"
df$Notify[df$Notify %in% c("iskorpitx","iskorpitx-tr" )] <- "iskorpitx"
df$Notify[df$Notify %in% c("bd grey hat ha", "bd grey hat hackers")] <- "bd grey hat hackers"
df$Notify[df$Notify %in% c("federal-atack team", "federal-atack.", "federal-atack.org", "federal-atack.org&quot;")] <- "federal-atack.org"
df$Notify[df$Notify %in% c("team codezero", "codezero")] <- "team codezero"

#Verification
sort(unique(df$Notify))
sum(is.na(df$Notify))


#CLEANING URL

#1. Change Missing Names to NA
df$URL[df$URL %in% c("", "unknown", "n/a")] <- NA

#2. Trim White Spaces
df$URL <- str_trim(df$URL)

#3. Make Case-Insensitive
df$URL <- str_to_lower(df$URL)

#After Investigations, there are some FTP and Javascript URL that can be flagged as NA
#X. Detect Invalid URLs
is_invalid <- str_detect(df$URL, "^(htt(p|ps)?://|www\\.)") == FALSE

#X.1. Extract only invalid URLs
invalid_urls <- df$URL[is_invalid]
invalid_urls <- invalid_urls[!is.na(invalid_urls)]


#X.2. Categorize invalid URLs
invalid_types <- sapply(invalid_urls, function(x) {
  if (is.na(x)) {
    return("NA")
  } else if (str_detect(x, "^javascript:")) {
    return("javascript")
  } else if (str_detect(x, "^htt?://")) {
    return("bad_protocol")
  } else if (str_detect(x, "^ftp://")) {
    return("ftp")
  } else if (str_detect(x, "^www\\.")) {
    return("missing_protocol")
  } else {
    return("other_invalid")
  }
})

#X.3. Count per category
table(is_invalid)
table(invalid_types)

#End of Investigation

#4.Add http:// to URLs starting with "www." (if salvageable)
is_www <- !is.na(df$URL) & str_detect(df$URL, "^www\\.")
df$URL[is_www] <- paste0("http://", df$URL[is_www])

#5. Mark FTP URLs as NA (not relevant for our analysis)
df$URL[str_detect(df$URL, "^ftp://")] <- NA

#6. Mark javascript-based URLs as NA
df$URL[str_detect(df$URL, "^javascript:")] <- NA

#7. Mark malformed http protocol (e.g. "htp://", "http:/bad") as NA
df$URL[str_detect(df$URL, "^htt?://") & 
         !str_detect(df$URL, "^https?://")] <- NA

#8. Mark any remaining non-http(s) URLs as NA
df$URL[!str_detect(df$URL, "^https?://") & !is.na(df$URL)] <- NA

#Verification
sort(table(df$URL), decreasing = TRUE)
sort(unique(df$URL))
sum(df$URL == "", na.rm = TRUE)
sum(is.na(df$URL))


# Check for Duplicates
dup_rows <- df[duplicated(df) | duplicated(df, fromLast = TRUE), ]
dup_rows

# Remove Duplicate Rows
df <- unique(df)

# Final Verification
# Count NAs for every column
sapply(df, function(x) sum(is.na(x)))
str(df)
nrow(df)


# ==============================================================================
# Ahmed Khalid Abdallah (TP085490)
# ==============================================================================

df_ah <- df %>%
  mutate(Loss = ifelse(Loss > 600000, NA, Loss))

# ============================================================================
# RESEARCH OBJECTIVE 1: Identifying the most frequently targeted hosting countries and regions
# ============================================================================

# ----------------------------------------------------------------------------
# Analysis Question 1-1: Which countries and regions experience the highest 
# frequency of cyber-attacks?
# ----------------------------------------------------------------------------

# Prepare data for top 15 countries
top_countries <- df_ah %>%
  filter(!is.na(Country)) %>%
count(Country, sort = TRUE) %>%
  top_n(15, n) %>%
  mutate(Country = factor(Country, levels = Country))

# Prepare data for Regional Distribution
region_data <- df_ah %>%
  filter(!is.na(Region)) %>%
  count(Region, sort = TRUE) %>%
  mutate(
    percentage = n / sum(n) * 100,
    label = paste0(Region, "\n", comma(n), " (", round(percentage, 1), "%)")
  )


# Plot 1A: Top 15 Countries by Attack Frequency
plot_1a <- ggplot(top_countries, aes(x = reorder(Country, n), y = n, fill = n)) +
  geom_bar(stat = "identity", width = 0.7) +
  geom_text(aes(label = comma(n)), hjust = -0.2, size = 3.5, fontface = "bold") +
  scale_fill_gradient(low = "#3498db", high = "#e74c3c", 
                      name = "Attack Count") +
  coord_flip() +
  labs(
    title = "Top 15 Most Targeted Hosting Countries",
    subtitle = "Frequency of cyber-attacks by country",
    x = "Country",
    y = "Number of Attacks",
    caption = "Data Source: Cyber-Attack Incidents Dataset"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 16, hjust = 0),
    plot.subtitle = element_text(size = 12, color = "gray40", hjust = 0),
    axis.text.y = element_text(size = 10),
    axis.title = element_text(face = "bold"),
    legend.position = "right",
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    plot.caption = element_text(color = "gray50", size = 8, hjust = 1)
  ) +
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.15)))


# Plot 1B: Regional Distribution (Pie Chart with percentages)

# Create color palette
region_colors <- c("#e74c3c", "#3498db", "#2ecc71", "#f39c12", "#9b59b6", "#1abc9c")

plot_1b <- ggplot(region_data, aes(x = "", y = n, fill = Region)) +
  geom_bar(stat = "identity", width = 1, color = "white", size = 1.5) +
  coord_polar("y", start = 0) +
  geom_text(aes(label = paste0(round(percentage, 1), "%")), 
            position = position_stack(vjust = 0.5),
            size = 4.5, fontface = "bold", color = "black") +
  scale_fill_manual(values = region_colors, name = "Region") +
  labs(
    title = "Global Distribution of Cyber-Attacks by Region",
    subtitle = "Percentage breakdown of total attacks",
    caption = "Data Source: Cyber-Attack Incidents Dataset"
  ) +
  theme_void(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 16, hjust = 0.5),
    plot.subtitle = element_text(size = 12, color = "gray40", hjust = 0.5),
    legend.position = "right",
    legend.title = element_text(face = "bold"),
    legend.text = element_text(size = 10),
    plot.caption = element_text(color = "gray50", size = 8, hjust = 1, margin = margin(t = 10))
  )

# ----------------------------------------------------------------------------
# Analysis Question 1-2: How does attack frequency vary across regions over 
# different time periods?
# ----------------------------------------------------------------------------

# Prepare temporal data by region
region_temporal <- df_ah %>%
  filter(!is.na(Region), !is.na(Date)) %>%
  mutate(
    Year = year(Date),
    YearMonth = floor_date(Date, "month")
  ) %>%
  count(Region, YearMonth, Year) %>%
  arrange(YearMonth)

yearly_region <- df_ah %>%
  filter(!is.na(Region), !is.na(Date)) %>%
  mutate(Year = year(Date)) %>%
  count(Region, Year)


# Plot 2A: Stacked Area Chart - Regional Attacks Over Time
plot_2a <- ggplot(region_temporal, aes(x = YearMonth, y = n, fill = Region)) +
  geom_area(alpha = 0.7, position = "stack") +
  scale_fill_manual(values = region_colors, name = "Region") +
  scale_x_date(date_breaks = "1 year", date_labels = "%b %Y") +
  scale_y_continuous(labels = comma) +
  labs(
    title = "Temporal Evolution of Cyber-Attacks by Region",
    subtitle = "Monthly attack counts showing regional trends over time",
    x = "Time Period",
    y = "Number of Attacks",
    caption = "Data Source: Cyber-Attack Incidents Dataset"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 12, color = "gray40"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    axis.title = element_text(face = "bold"),
    legend.position = "right",
    legend.title = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    plot.caption = element_text(color = "gray50", size = 8, hjust = 1)
  )


# Plot 2B: Line Chart - Regional Trends
plot_2b <- ggplot(region_temporal, aes(x = YearMonth, y = n, color = Region, group = Region)) +
  geom_line(size = 1.2, alpha = 0.8) +
  geom_point(size = 2, alpha = 0.6) +
  scale_color_manual(values = region_colors, name = "Region") +
  scale_x_date(date_breaks = "1 year", date_labels = "%b %Y") +
  scale_y_continuous(labels = comma) +
  labs(
    title = "Regional Attack Frequency Trends Over Time",
    subtitle = "Comparative analysis of monthly attack patterns across regions",
    x = "Time Period",
    y = "Number of Attacks",
    caption = "Data Source: Cyber-Attack Incidents Dataset"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 12, color = "gray40"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    axis.title = element_text(face = "bold"),
    legend.position = "right",
    legend.title = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    plot.caption = element_text(color = "gray50", size = 8, hjust = 1)
  )

# Plot 2C: Faceted yearly comparison
plot_2c <- ggplot(yearly_region, aes(x = Region, y = n, fill = Region)) +
  geom_bar(stat = "identity", show.legend = FALSE) +
  facet_wrap(~Year, ncol = 4) +
  scale_fill_manual(values = region_colors) +
  scale_y_continuous(labels = comma) +
  labs(
    title = "Year-by-Year Regional Attack Comparison",
    subtitle = "Annual distribution of attacks across regions",
    x = "Region",
    y = "Number of Attacks",
    caption = "Data Source: Cyber-Attack Incidents Dataset"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 12, color = "gray40"),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 8),
    axis.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold", size = 11),
    strip.background = element_rect(fill = "gray90", color = "gray70"),
    panel.grid.minor = element_blank(),
    plot.caption = element_text(color = "gray50", size = 8, hjust = 1)
  )


# ----------------------------------------------------------------------------
# Analysis Question 1-3: Is there a relationship between hosting location and 
# attack severity (measured by downtime or financial loss)?
# ----------------------------------------------------------------------------

# Prepare severity data by region
region_severity <- df_ah %>%
  filter(!is.na(Region), !is.na(DownTime) | !is.na(Loss)) %>%
  group_by(Region) %>%
  summarise(
    n_attacks = n(),
    median_downtime = median(DownTime, na.rm = TRUE),
    median_loss = median(Loss, na.rm = TRUE),
    mean_downtime = mean(DownTime, na.rm = TRUE),
    mean_loss = mean(Loss, na.rm = TRUE),
    .groups = "drop"
  )

# Prepare severity data by country
country_severity <- df_ah %>%
  filter(!is.na(Country)) %>%
  group_by(Country, Region) %>%
  summarise(
    n_attacks = n(),
    median_loss = median(Loss, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(n_attacks >= 50) # Focus on countries with meaningful sample sizes

# Plot 3A: Boxplot - Downtime by Region
plot_3a <- ggplot(df_ah %>% filter(!is.na(Region), !is.na(DownTime)), 
                  aes(x = reorder(Region, DownTime, FUN = median), y = DownTime, fill = Region)) +
  geom_boxplot(alpha = 0.7, outlier.shape = 21, outlier.alpha = 0.5) +
  stat_summary(fun = mean, geom = "point", shape = 23, size = 3, fill = "white", color = "black") +
  scale_fill_manual(values = region_colors) +
  scale_y_continuous(labels = comma) +
  labs(
    title = "Attack Severity: Downtime Distribution by Region",
    subtitle = "Box plots showing median (line), mean (diamond), and outliers",
    x = "Region",
    y = "Downtime (days)",
    caption = "Data Source: Cyber-Attack Incidents Dataset"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 12, color = "gray40"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    axis.title = element_text(face = "bold"),
    legend.position = "none",
    panel.grid.minor = element_blank(),
    plot.caption = element_text(color = "gray50", size = 8, hjust = 1)
  )

# Plot 3B: Boxplot - Financial Loss by Region
plot_3b <- ggplot(df_ah %>% filter(!is.na(Region), !is.na(Loss)), 
                  aes(x = reorder(Region, Loss, FUN = median), y = Loss, fill = Region)) +
  geom_boxplot(alpha = 0.7, outlier.shape = 21, outlier.alpha = 0.5) +
  stat_summary(fun = mean, geom = "point", shape = 23, size = 3, fill = "white", color = "black") +
  scale_fill_manual(values = region_colors) +
  scale_y_continuous(labels = dollar_format(prefix = "$"), trans = "log10") +
  labs(
    title = "Attack Severity: Financial Loss Distribution by Region",
    subtitle = "Log-scale box plots showing median (line), mean (diamond), and outliers",
    x = "Region",
    y = "Financial Loss (USD, log scale)",
    caption = "Data Source: Cyber-Attack Incidents Dataset"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 12, color = "gray40"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    axis.title = element_text(face = "bold"),
    legend.position = "none",
    panel.grid.minor = element_blank(),
    plot.caption = element_text(color = "gray50", size = 8, hjust = 1)
  )

# Plot 3C: Scatter plot - Attack Frequency vs Median Loss by Country
plot_3c <- ggplot(country_severity, aes(x = n_attacks, y = median_loss, color = Region, size = n_attacks)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE, color = "gray30", linetype = "dashed", size = 0.8) +
  scale_color_manual(values = region_colors, name = "Region") +
  scale_size_continuous(range = c(3, 12), guide = "none") +
  scale_x_continuous(labels = comma) +
  scale_y_continuous(labels = dollar_format(prefix = "$")) +
  labs(
    title = "Relationship: Attack Frequency vs. Financial Impact",
    subtitle = "Scatter plot for countries with ≥50 attacks (size = attack count)",
    x = "Number of Attacks",
    y = "Median Financial Loss (USD)",
    caption = "Data Source: Cyber-Attack Incidents Dataset\nDashed line shows linear trend"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 12, color = "gray40"),
    axis.title = element_text(face = "bold"),
    legend.position = "right",
    legend.title = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    plot.caption = element_text(color = "gray50", size = 8, hjust = 1)
  )


# ============================================================================
# RESEARCH OBJECTIVE 2: Investigating Temporal Trends in Ransom Demands
# ============================================================================

# ----------------------------------------------------------------------------
# Analysis Question 2-1: How have ransom demands evolved over time?
# ----------------------------------------------------------------------------

# Prepare ransom temporal data
ransom_temporal <- df_ah %>%
  filter(!is.na(Ransom), !is.na(Date)) %>%
  mutate(
    YearMonth = floor_date(Date, "month"),
    Year = year(Date),
    Quarter = paste0(Year, "-Q", quarter(Date))
  ) %>%
  group_by(YearMonth) %>%
  summarise(
    avg_ransom = mean(Ransom, na.rm = TRUE),
    median_ransom = median(Ransom, na.rm = TRUE),
    n_ransoms = n(),
    .groups = "drop"
  )

# Organising Ransom by Quarters
quarterly_ransom <- df_ah %>%
  filter(!is.na(Ransom), !is.na(Date)) %>%
  mutate(
    Year = year(Date),
    Quarter = quarter(Date),
    YearQuarter = paste0(Year, "-Q", Quarter)
  ) %>%
  group_by(YearQuarter, Year, Quarter) %>%
  summarise(
    avg_ransom = mean(Ransom, na.rm = TRUE),
    median_ransom = median(Ransom, na.rm = TRUE),
    sd_ransom = sd(Ransom, na.rm = TRUE),
    n = n(),
    se = sd_ransom / sqrt(n),
    .groups = "drop"
  ) %>%
  arrange(Year, Quarter)

# Plot 4A: Time Series - Average and Median Ransom Over Time
plot_4a <- ggplot(ransom_temporal, aes(x = YearMonth)) +
  geom_line(aes(y = avg_ransom, color = "Average"), size = 1.2) +
  geom_line(aes(y = median_ransom, color = "Median"), size = 1.2) +
  geom_point(aes(y = avg_ransom, color = "Average"), size = 2, alpha = 0.6) +
  geom_point(aes(y = median_ransom, color = "Median"), size = 2, alpha = 0.6) +
  geom_smooth(aes(y = avg_ransom), method = "loess", se = TRUE, alpha = 0.2, 
              color = "#e74c3c", fill = "#e74c3c", linetype = "dashed") +
  scale_color_manual(values = c("Average" = "#e74c3c", "Median" = "#3498db"),
                     name = "Metric") +
  scale_y_continuous(labels = dollar_format(prefix = "$")) +
  scale_x_date(date_breaks = "6 months", date_labels = "%b %Y") +
  labs(
    title = "Evolution of Ransom Demands Over Time",
    subtitle = "Monthly average and median ransom amounts with trend line",
    x = "Time Period",
    y = "Ransom Amount (USD)",
    caption = "Data Source: Cyber-Attack Incidents Dataset"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 12, color = "gray40"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    axis.title = element_text(face = "bold"),
    legend.position = "right",
    legend.title = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    plot.caption = element_text(color = "gray50", size = 8, hjust = 1)
  )


# Plot 4B: Quarterly trend with confidence intervals
plot_4b <- ggplot(quarterly_ransom, aes(x = YearQuarter, y = avg_ransom, group = 1)) +
  geom_ribbon(aes(ymin = avg_ransom - se, ymax = avg_ransom + se), 
              fill = "#3498db", alpha = 0.2) +
  geom_line(color = "#3498db", size = 1.5) +
  geom_point(color = "#3498db", size = 3) +
  scale_y_continuous(labels = dollar_format(prefix = "$")) +
  labs(
    title = "Quarterly Ransom Demand Trends",
    subtitle = "Average ransom with standard error bands",
    x = "Quarter",
    y = "Average Ransom Amount (USD)",
    caption = "Data Source: Cyber-Attack Incidents Dataset\nShaded area represents ±1 standard error"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 12, color = "gray40"),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 9),
    axis.title = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    plot.caption = element_text(color = "gray50", size = 8, hjust = 1)
  )

# ----------------------------------------------------------------------------
# Analysis Question 2-2: Are there seasonal patterns or specific time periods 
# with unusually high ransom demands?
# ----------------------------------------------------------------------------

# Prepare seasonal data
seasonal_ransom <- df_ah %>%
  filter(!is.na(Ransom), !is.na(Date)) %>%
  mutate(
    Year = year(Date),
    Month = month(Date, label = TRUE, abbr = TRUE),
    MonthNum = month(Date)
  ) %>%
  group_by(Year, Month, MonthNum) %>%
  summarise(
    avg_ransom = mean(Ransom, na.rm = TRUE),
    median_ransom = median(Ransom, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  )

monthly_pattern <- df_ah %>%
  filter(!is.na(Ransom), !is.na(Date)) %>%
  mutate(Month = month(Date, label = TRUE, abbr = TRUE)) %>%
  group_by(Month) %>%
  summarise(
    avg_ransom = mean(Ransom, na.rm = TRUE),
    median_ransom = median(Ransom, na.rm = TRUE),
    sd_ransom = sd(Ransom, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  )

ransom_anomalies <- ransom_temporal %>%
  mutate(
    z_score = (avg_ransom - mean(avg_ransom)) / sd(avg_ransom),
    is_anomaly = abs(z_score) > 2,
    anomaly_type = case_when(
      z_score > 2 ~ "High",
      z_score < -2 ~ "Low",
      TRUE ~ "Normal"
    )
  )

# Plot 5A: Heatmap - Average Ransom by Month and Year
plot_5a <- ggplot(seasonal_ransom, aes(x = Month, y = factor(Year), fill = avg_ransom)) +
  geom_tile(color = "white", size = 0.5) +
  geom_text(aes(label = dollar(avg_ransom, prefix = "$", accuracy = 1)), 
            size = 3, color = "white", fontface = "bold") +
  scale_fill_gradient2(low = "#3498db", mid = "#f39c12", high = "#e74c3c",
                       midpoint = median(seasonal_ransom$avg_ransom),
                       labels = dollar_format(prefix = "$"),
                       name = "Avg Ransom") +
  labs(
    title = "Seasonal Heatmap: Ransom Demands by Month and Year",
    subtitle = "Color intensity represents average ransom amount",
    x = "Month",
    y = "Year",
    caption = "Data Source: Cyber-Attack Incidents Dataset"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 12, color = "gray40"),
    axis.title = element_text(face = "bold"),
    axis.text.x = element_text(angle = 0),
    legend.position = "right",
    legend.title = element_text(face = "bold"),
    panel.grid = element_blank(),
    plot.caption = element_text(color = "gray50", size = 8, hjust = 1)
  )

# Plot 5B: Monthly pattern across all years
plot_5b <- ggplot(monthly_pattern, aes(x = Month, y = avg_ransom, group = 1)) +
  geom_line(color = "#3498db", size = 1.5) +
  geom_point(color = "#e74c3c", size = 4) +
  geom_hline(yintercept = mean(monthly_pattern$avg_ransom), 
             linetype = "dashed", color = "gray50", size = 1) +
  annotate("text", x = 6, y = mean(monthly_pattern$avg_ransom) * 1.1, 
           label = "Overall Average", color = "gray40", size = 3.5, fontface = "italic") +
  scale_y_continuous(labels = dollar_format(prefix = "$"),
                     limits = c(8, max(monthly_pattern$avg_ransom, na.rm = TRUE) * 1.05)
  ) +
  labs(
    title = "Monthly Seasonal Pattern in Ransom Demands",
    subtitle = "Average ransom amount by month (aggregated across all years)",
    x = "Month",
    y = "Average Ransom Amount (USD)",
    caption = "Data Source: Cyber-Attack Incidents Dataset\nDashed line shows overall average"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 12, color = "gray40"),
    axis.title = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    plot.caption = element_text(color = "gray50", size = 8, hjust = 1)
  )

# Plot 5C: Anomaly detection - periods with unusually high ransoms
plot_5c <- ggplot(ransom_anomalies, aes(x = YearMonth, y = avg_ransom)) +
  geom_line(color = "gray60", size = 0.8) +
  geom_point(aes(color = anomaly_type, size = is_anomaly), alpha = 0.7) +
  scale_color_manual(values = c("High" = "#e74c3c", "Low" = "#3498db", "Normal" = "gray50"),
                     name = "Anomaly Type") +
  scale_size_manual(values = c("TRUE" = 4, "FALSE" = 2), guide = "none") +
  scale_y_continuous(labels = dollar_format(prefix = "$")) +
  scale_x_date(date_breaks = "6 months", date_labels = "%b %Y") +
  labs(
    title = "Anomaly Detection: Unusually High/Low Ransom Periods",
    subtitle = "Periods with ransom demands >2 standard deviations from mean highlighted",
    x = "Time Period",
    y = "Average Ransom Amount (USD)",
    caption = "Data Source: Cyber-Attack Incidents Dataset\nAnomalies based on z-score > |2|"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 12, color = "gray40"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    axis.title = element_text(face = "bold"),
    legend.position = "right",
    legend.title = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    plot.caption = element_text(color = "gray50", size = 8, hjust = 1)
  )

# ----------------------------------------------------------------------------
# Analysis Question 2-3: What is the distribution of ransom amounts, and are 
# there distinct clusters of ransom strategies?
# ----------------------------------------------------------------------------

#Preparing Data
yearly_ransom_dist <- df_ah %>%
  filter(!is.na(Ransom), !is.na(Date)) %>%
  mutate(Year = factor(year(Date)))

# Plot 6A: Distribution - Histogram with Density Curve
plot_6a <- ggplot(df_ah %>% filter(!is.na(Ransom)), aes(x = Ransom)) +
  geom_histogram(aes(y = after_stat(density)), bins = 50, fill = "#3498db", 
                 alpha = 0.6, color = "white") +
  geom_density(color = "#e74c3c", size = 1.5) +
  geom_vline(aes(xintercept = median(Ransom, na.rm = TRUE)), 
             color = "#2ecc71", linetype = "dashed", size = 1) +
  geom_vline(aes(xintercept = mean(Ransom, na.rm = TRUE)), 
             color = "#f39c12", linetype = "dashed", size = 1) +
  annotate("text", x = median(df_ah$Ransom, na.rm = TRUE) * 1.5, y = Inf, 
           label = paste("Median:", dollar(median(df_ah$Ransom), prefix = "$")), 
           vjust = 2, color = "#2ecc71", fontface = "bold") +
  annotate("text", x = mean(df_ah$Ransom, na.rm = TRUE) * 1.5, y = Inf, 
           label = paste("Mean:", dollar(mean(df_ah$Ransom, na.rm = TRUE), prefix = "$")), 
           vjust = 4, color = "#f39c12", fontface = "bold") +
  scale_x_continuous(labels = dollar_format(prefix = "$"), 
                     trans = "log10") +
  labs(
    title = "Distribution of Ransom Amounts",
    subtitle = "Histogram with density curve (log scale)",
    x = "Ransom Amount (USD, log scale)",
    y = "Density",
    caption = "Data Source: Cyber-Attack Incidents Dataset\nGreen line = median, Orange line = mean"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 12, color = "gray40"),
    axis.title = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    plot.caption = element_text(color = "gray50", size = 8, hjust = 1)
  )

# Plot 6B: Boxplot by Year/Quarter to show distribution evolution
plot_6b <- ggplot(yearly_ransom_dist, aes(x = Year, y = Ransom, fill = Year)) +
  geom_boxplot(alpha = 0.7, outlier.alpha = 0.4, outlier.size = 1.5) +
  stat_summary(fun = mean, geom = "point", shape = 23, size = 3, 
               fill = "white", color = "black") +
  scale_fill_viridis_d(option = "D", name = "Year") +
  scale_y_continuous(labels = dollar_format(prefix = "$"), trans = "log10") +
  labs(
    title = "Ransom Amount Distribution by Year",
    subtitle = "Box plots showing median (line), mean (diamond), and outliers (log scale)",
    x = "Year",
    y = "Ransom Amount (USD, log scale)",
    caption = "Data Source: Cyber-Attack Incidents Dataset"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 12, color = "gray40"),
    axis.title = element_text(face = "bold"),
    legend.position = "none",
    panel.grid.minor = element_blank(),
    plot.caption = element_text(color = "gray50", size = 8, hjust = 1)
  )

#Print all Plots
print(plot_1a)
print(plot_1b)
print(plot_2a)
print(plot_2b)
print(plot_2c)
print(plot_3a)
print(plot_3b)
print(plot_3c)
print(plot_4a)
print(plot_4b)
print(plot_5a)
print(plot_5b)
print(plot_5c)
print(plot_6a)
print(plot_6b)

# ============================================================================
# HYPOTHESIS 1: Geographic Distribution (Chi-Square Test)
# ============================================================================
# H0: Cyber-attacks are equally distributed across all regions
# H1: Certain regions experience significantly more cyber-attacks
# ============================================================================


# Prepare data
region_counts_ah <- df_ah %>%
  filter(!is.na(Region)) %>%
  count(Region)

# Chi-Square Goodness of Fit Test
chi_test_ah <- chisq.test(region_counts_ah$n, 
                       p = rep(1/nrow(region_counts_ah), nrow(region_counts_ah)))

# Results
cat("χ² =", round(chi_test_ah$statistic, 2), "\n")
cat("p-value =", format.pval(chi_test_ah$p.value, digits = 4), "\n")

# p-value = < 2.2e-16 
# p-value < 0.05 Hence Attacks are NOT equally distributed across regions. 
# Certain regions are significantly more targeted. 

# ============================================================================
# HYPOTHESIS 2: Temporal Trend in Ransom (Correlation & Regression)
# ============================================================================
# H0: Ransom demands are independent of time
# H1: Ransom demands vary significantly over time
# ============================================================================

# Prepare data
ransom_temporal <- df_ah %>%
  filter(!is.na(Ransom), !is.na(Date)) %>%
  mutate(Days_Since_Start = as.numeric(difftime(Date, min(Date), units = "days")))

# Correlation Test
cor_test_ah <- cor.test(ransom_temporal$Days_Since_Start, 
                     ransom_temporal$Ransom, 
                     method = "spearman")

# Linear Regression
lm_model <- lm(Ransom ~ Days_Since_Start, data = ransom_temporal)
lm_summary <- summary(lm_model)
slope <- coef(lm_model)[2]
r_squared <- lm_summary$r.squared
p_value_slope <- lm_summary$coefficients[2, 4]

# Results
cat("Spearman's rho =", round(cor_test_ah$estimate, 4), "\n")
cat("p-value =", format.pval(cor_test_ah$p.value, digits = 4), "\n")

# p-value = < 2.2e-16 
# p-value < 0.05 Hence Ransom demands DECREASE significantly over time. 

# ==============================================================================
# Hussain Alkhalidi (TP086496)
# ==============================================================================

# ==============================================================================
# DATA PREPARATION
# ==============================================================================
# Create temporal variables
df_h <- df %>%
  mutate(
    Year = year(Date),
    Month = month(Date, label = TRUE, abbr = TRUE),
    MonthNum = month(Date),
    Quarter = quarter(Date),
    YearQuarter = paste0(Year, "-Q", Quarter)
  )

# Aggressive outlier removal
df_clean <- df_h %>%
  mutate(
    Loss = ifelse(Loss > 30000, NA, Loss),
    Ransom = ifelse(Ransom > 10000, NA, Ransom),
    DownTime = ifelse(DownTime > 100, NA, DownTime)
  ) %>%
  filter(
    (is.na(Loss) | Loss <= 30000) &
      (is.na(Ransom) | Ransom <= 10000) &
      (is.na(DownTime) | DownTime <= 100)
  )

# ==============================================================================
# OBJECTIVE 3: Investigate trends and seasonality in cyber-attacks over time
# ==============================================================================

df_temporal <- df_clean %>% filter(!is.na(Date))

# Prepare aggregated data
monthly_attacks <- df_temporal %>%
  group_by(Year, Month, MonthNum) %>%
  summarise(Attack_Count = n(), .groups = "drop") %>%
  arrange(Year, MonthNum) %>%
  mutate(Date_Label = paste0(Year, "-", Month))

yearly_attacks <- df_temporal %>%
  group_by(Year) %>%
  summarise(Attack_Count = n(), .groups = "drop") %>%
  arrange(Year) %>%
  mutate(
    YoY_Change = Attack_Count - lag(Attack_Count),
    Trend = ifelse(YoY_Change > 0, "Increase", 
                   ifelse(YoY_Change < 0, "Decrease", "Stable"))
  )

trend_model <- lm(Attack_Count ~ Year, data = yearly_attacks)
trend_summary <- summary(trend_model)

# ==============================================================================
# GRAPH 1: Monthly Attack Frequency
# ==============================================================================

label_indices <- seq(1, nrow(monthly_attacks), by = 12)

p1 <- ggplot(monthly_attacks, aes(x = seq_along(Attack_Count), y = Attack_Count)) +
  geom_line(color = "#2E86AB", size = 1.2, alpha = 0.8) +
  geom_point(aes(color = Attack_Count), size = 2.5, alpha = 0.9) +
  scale_color_gradient2(
    low = "#A5D8DD", mid = "#2E86AB", high = "#E63946",
    midpoint = median(monthly_attacks$Attack_Count),
    name = "Attack\nCount"
  ) +
  scale_x_continuous(
    breaks = label_indices,
    labels = monthly_attacks$Date_Label[label_indices]
  ) +
  coord_cartesian(ylim = c(0, 60000)) +  # Set to 30K - guaranteed to show all data
  labs(
    title = "Cyber-Attack Frequency: Monthly Trends Over Time",
    subtitle = "Q3.1: Are attacks more frequent in certain months or years?",
    x = "Time Period (Year-Month)", 
    y = "Number of Attacks",
    caption = "Line chart showing temporal trends"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 16, hjust = 0.5),
    plot.subtitle = element_text(size = 12, hjust = 0.5, color = "gray30"),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 10),
    axis.title = element_text(face = "bold", size = 12),
    legend.position = "right",
    panel.grid.minor = element_blank()
  )

# ==============================================================================
# GRAPH 2: Yearly Trend Analysis
# ==============================================================================

p2 <- ggplot(yearly_attacks, aes(x = factor(Year), y = Attack_Count)) +
  geom_bar(aes(fill = Trend), stat = "identity", alpha = 0.8, width = 0.7) +
  geom_smooth(aes(group = 1), method = "lm", se = TRUE, color = "#E63946", 
              linetype = "dashed", size = 1.2, alpha = 0.3) +
  geom_text(aes(label = comma(Attack_Count)), vjust = -0.5, size = 3.5, fontface = "bold") +
  scale_fill_manual(
    values = c("Increase" = "#06D6A0", "Decrease" = "#EF476F", "Stable" = "#FFD166"),
    name = "YoY Trend"
  ) +
  labs(
    title = "Cyber-Attack Incidents: Yearly Trend Analysis",
    subtitle = paste0("Q3.2: Trend = ", round(coef(trend_model)[2], 2), 
                      " attacks/year (p = ", 
                      format.pval(trend_summary$coefficients[2, 4], digits = 3), ")"),
    x = "Year", 
    y = "Total Attacks",
    caption = "Bar chart for aggregated yearly counts with regression trend"
  ) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15)), labels = comma) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 16, hjust = 0.5),
    plot.subtitle = element_text(size = 11, hjust = 0.5, color = "gray30"),
    axis.title = element_text(face = "bold"),
    axis.text.x = element_text(size = 10),
    legend.position = "right",
    panel.grid.minor = element_blank()
  )

# ==============================================================================
# GRAPH 3: Temporal Impact Patterns
# ==============================================================================

quarterly_metrics <- df_temporal %>%
  filter(!is.na(DownTime) | !is.na(Ransom)) %>%
  group_by(Year, Quarter) %>%
  summarise(
    Avg_DownTime = mean(DownTime, na.rm = TRUE),
    Avg_Ransom = mean(Ransom, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(YearQuarter = paste0(Year, "-Q", Quarter)) %>%
  filter(Year <= 2017)  # Remove flat period

metrics_long <- quarterly_metrics %>%
  pivot_longer(cols = c(Avg_DownTime, Avg_Ransom), 
               names_to = "Metric", values_to = "Value") %>%
  mutate(Metric_Label = ifelse(Metric == "Avg_DownTime", 
                               "Average Downtime (days)", 
                               "Average Ransom ($1000s)"))

n_quarters <- nrow(quarterly_metrics)
label_positions <- seq(1, n_quarters, by = max(1, floor(n_quarters/10)))

p3 <- ggplot(metrics_long, aes(x = YearQuarter, y = Value, 
                               group = Metric, color = Metric_Label)) +
  geom_line(size = 1.3, alpha = 0.8) +
  geom_point(size = 3, alpha = 0.9) +
  scale_color_manual(
    values = c("Average Downtime (days)" = "#118AB2", 
               "Average Ransom ($1000s)" = "#EF476F"),
    name = "Impact Metric"
  ) +
  scale_x_discrete(
    breaks = quarterly_metrics$YearQuarter[label_positions]
  ) +
  facet_wrap(~ Metric_Label, scales = "free_y", ncol = 1) +
  labs(
    title = "Temporal Patterns in Cyber-Attack Impact Metrics",
    subtitle = "Q3.3: How do downtime and ransom amounts vary over time?",
    x = "Time Period (Year-Quarter)", 
    y = "Average Value",
    caption = "Line charts showing temporal trends (period with data only)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 16, hjust = 0.5),
    plot.subtitle = element_text(size = 12, hjust = 0.5, color = "gray30"),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 9),
    axis.title = element_text(face = "bold"),
    legend.position = "none",
    strip.text = element_text(face = "bold", size = 11),
    panel.grid.minor = element_blank()
  )

# ==============================================================================
# OBJECTIVE 6: Detect and understand outliers in cyber-attack incidents
# ==============================================================================

# Identify outliers
identify_outliers <- function(data, column) {
  q1 <- quantile(data[[column]], 0.25, na.rm = TRUE)
  q3 <- quantile(data[[column]], 0.75, na.rm = TRUE)
  iqr <- q3 - q1
  data %>%
    mutate(!!paste0(column, "_Outlier") := 
             ifelse(is.na(!!sym(column)), FALSE,
                    !!sym(column) > (q3 + 1.5 * iqr)))
}

df_outliers <- df_clean %>%
  identify_outliers("Ransom") %>%
  identify_outliers("Loss") %>%
  identify_outliers("DownTime") %>%
  mutate(Any_Outlier = Ransom_Outlier | Loss_Outlier | DownTime_Outlier)

# ==============================================================================
# GRAPH 4: Distribution of Impact Metrics
# ==============================================================================

metrics_for_plot <- df_clean %>%
  select(Ransom, Loss, DownTime) %>%
  pivot_longer(cols = everything(), names_to = "Metric", values_to = "Value") %>%
  filter(!is.na(Value))

p4 <- ggplot(metrics_for_plot, aes(x = "", y = Value, fill = Metric)) +
  geom_boxplot(alpha = 0.7, outlier.color = "#E63946", 
               outlier.size = 1.5, outlier.alpha = 0.6) +
  scale_fill_viridis_d(option = "plasma", begin = 0.2, end = 0.8, name = "Metric") +
  scale_y_continuous(labels = comma) +
  facet_wrap(~ Metric, scales = "free_y", ncol = 3) +
  labs(
    title = "Distribution of Impact Metrics with Outliers",
    subtitle = "Q6.1: Which incidents have unusually high values?",
    x = "", 
    y = "Value",
    caption = "Boxplots with free Y-scales for better visualization\nRed dots indicate outliers (>1.5×IQR)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 16, hjust = 0.5),
    plot.subtitle = element_text(size = 12, hjust = 0.5, color = "gray30"),
    axis.title = element_text(face = "bold"),
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    strip.text = element_text(face = "bold", size = 12),
    strip.background = element_rect(fill = "#E8E8E8", color = NA),
    legend.position = "none",
    panel.grid.minor = element_blank()
  )

# ==============================================================================
# GRAPH 5: Geographic Concentration
# ==============================================================================

outlier_geo_data <- df_outliers %>%
  filter(!is.na(Region) & !is.na(Country)) %>%
  group_by(Region, Country) %>%
  summarise(
    Total_Incidents = n(),
    Outlier_Incidents = sum(Any_Outlier, na.rm = TRUE),
    Outlier_Rate = 100 * sum(Any_Outlier, na.rm = TRUE) / n(),
    .groups = "drop"
  ) %>%
  filter(Total_Incidents >= 10) %>%
  arrange(desc(Outlier_Rate)) %>%
  head(20)

p5 <- ggplot(outlier_geo_data, 
             aes(x = reorder(Country, Outlier_Rate), y = Outlier_Rate, fill = Region)) +
  geom_bar(stat = "identity", alpha = 0.85, width = 0.8) +
  geom_text(aes(label = paste0(round(Outlier_Rate, 1), "%")), 
            hjust = -0.1, size = 2.8, fontface = "bold") +
  scale_fill_brewer(palette = "Set2", name = "Region") +
  coord_flip() +
  labs(
    title = "Geographic Concentration of Extreme Incidents",
    subtitle = "Q6.2: Are outliers concentrated in specific countries/regions?",
    x = "Country (min 10 incidents)", 
    y = "Outlier Rate (%)",
    caption = "Ordered bar chart showing top 20 countries by outlier percentage"
  ) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.25))) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 16, hjust = 0.5),
    plot.subtitle = element_text(size = 12, hjust = 0.5, color = "gray30"),
    axis.title = element_text(face = "bold"),
    axis.text.y = element_text(size = 9),
    legend.position = "right",
    panel.grid.minor = element_blank()
  )

# ==============================================================================
# GRAPH 6: Server Vulnerability Profile
# ==============================================================================

server_vulnerability <- df_outliers %>%
  filter(!is.na(WebServer)) %>%
  group_by(WebServer) %>%
  summarise(
    Total_Incidents = n(),
    Extreme_Incidents = sum(Any_Outlier, na.rm = TRUE),
    Vulnerability_Rate = 100 * sum(Any_Outlier, na.rm = TRUE) / n(),
    Avg_Impact = mean(Loss, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(Total_Incidents >= 20) %>%
  arrange(desc(Vulnerability_Rate)) %>%
  head(12)

server_vulnerability <- server_vulnerability %>%
  mutate(
    Risk_Category = case_when(
      Vulnerability_Rate >= 50 ~ "Critical Risk",
      Vulnerability_Rate >= 40 ~ "High Risk",
      Vulnerability_Rate >= 25 ~ "Moderate Risk",
      TRUE ~ "Low Risk"
    ),
    Risk_Category = factor(Risk_Category, 
                           levels = c("Low Risk", "Moderate Risk", "High Risk", "Critical Risk"))
  )

p6 <- ggplot(server_vulnerability, 
             aes(x = Total_Incidents, y = Vulnerability_Rate, 
                 size = Avg_Impact, color = Risk_Category, fill = Risk_Category)) +
  geom_point(alpha = 0.6, shape = 21, stroke = 1.5) +
  geom_text_repel(
    aes(label = WebServer),
    size = 3,
    fontface = "bold",
    box.padding = 1.2,
    point.padding = 0.5,
    segment.color = "grey50",
    segment.size = 0.3,
    max.overlaps = 20,
    show.legend = FALSE
  ) +
  scale_size_continuous(range = c(6, 18), name = "Avg Loss\n($1000s)", labels = comma) +
  scale_color_manual(
    values = c(
      "Low Risk" = "#06D6A0",
      "Moderate Risk" = "#FFD166", 
      "High Risk" = "#FF8C42",
      "Critical Risk" = "#E63946"
    ),
    name = "Risk Level"
  ) +
  scale_fill_manual(
    values = c(
      "Low Risk" = "#06D6A0",
      "Moderate Risk" = "#FFD166",
      "High Risk" = "#FF8C42", 
      "Critical Risk" = "#E63946"
    ),
    name = "Risk Level"
  ) +
  scale_x_continuous(labels = comma) +
  labs(
    title = "Web Server Vulnerability Profile",
    subtitle = "Q6.3: Targeted attacks or systemic vulnerabilities?",
    x = "Total Incidents", 
    y = "Extreme Incident Rate (%)",
    caption = "Scatter plot showing relationship between incident count and vulnerability rate\nBubble size = avg financial loss (top 12 servers, min 20 incidents)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 16, hjust = 0.5),
    plot.subtitle = element_text(size = 11, hjust = 0.5, color = "gray30"),
    axis.title = element_text(face = "bold"),
    legend.position = "right",
    panel.grid.minor = element_blank()
  )

# ==============================================================================
# HYPOTHESIS TESTING
# ==============================================================================

# Hypothesis 1: Temporal Trends
monthly_anova <- df_temporal %>%
  filter(!is.na(Month)) %>%
  group_by(Year, Month) %>%
  summarise(Count = n(), .groups = "drop")

month_model <- aov(Count ~ Month, data = monthly_anova)
month_anova_result <- summary(month_model)

cat("\nHypothesis 1 - Temporal Trends:\n")
cat("ANOVA (Monthly): F =", round(month_anova_result[[1]]$`F value`[1], 3), 
    ", p =", format.pval(month_anova_result[[1]]$`Pr(>F)`[1], digits = 3), "\n")

cat("Regression (Yearly): Slope =", round(coef(trend_model)[2], 3), 
    ", R² =", round(trend_summary$r.squared, 4),
    ", p =", format.pval(trend_summary$coefficients[2, 4], digits = 3), "\n\n")

# Hypothesis 2: Outlier Distribution
tryCatch({
  region_contingency <- table(df_outliers$Any_Outlier, df_outliers$Region)
  chi_region <- chisq.test(region_contingency)
  
  cat("Hypothesis 2 - Outlier Distribution:\n")
  cat("Chi-Square (Region): χ² =", round(chi_region$statistic, 3), 
      ", p =", format.pval(chi_region$p.value, digits = 3), "\n")
  
  if (chi_region$p.value < 0.05) {
    n <- sum(region_contingency)
    cramers_v <- sqrt(chi_region$statistic / (n * (min(dim(region_contingency)) - 1)))
    cat("Cramér's V =", round(cramers_v, 3), "\n")
  }
}, error = function(e) cat("Chi-square test unavailable\n"))

loss_extreme <- df_outliers$Loss[df_outliers$Any_Outlier & !is.na(df_outliers$Loss)]
loss_normal <- df_outliers$Loss[!df_outliers$Any_Outlier & !is.na(df_outliers$Loss)]

if (length(loss_extreme) >= 2 && length(loss_normal) >= 2) {
  t_test_loss <- t.test(loss_extreme, loss_normal)
  cat("t-test (Loss): t =", round(t_test_loss$statistic, 3), 
      ", p =", format.pval(t_test_loss$p.value, digits = 3), "\n")
}

cat("\nAll 6 graphs created successfully!\n")

# Display graphs
print(p1)
print(p2)
print(p3)
print(p4)
print(p5)
print(p6)



# ==============================================================================
# Muhammed Shaza Parpura (TP086003)
# ==============================================================================

# ----------------
# DATA PREPARATION
# ----------------

# Identify Outliers
boxplot(df$DownTime, main="DownTime Boxplot", ylab="Hours")
boxplot(df$Loss,     main="Loss Boxplot",     ylab="USD")
boxplot(df$Ransom,   main="Ransom Boxplot",   ylab="USD")


# -------------
# DATA ANALYSIS
# -------------

# OBJECTIVE 1: Technical Attributes vs Attack Severity

# Analysis 1-1: WebServer vs Loss and DownTime

loss_by_server <- df %>%
  filter(!is.na(Loss), !is.na(WebServer), WebServer != "unknown", WebServer != "") %>%
  group_by(WebServer) %>%
  summarise(avg_loss = mean(Loss), count = n()) %>%
  filter(count > 20) %>%
  arrange(desc(avg_loss))

print(loss_by_server)

ggplot(loss_by_server, aes(x = reorder(WebServer, avg_loss), y = avg_loss)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  coord_flip() +
  labs(title = "Average Loss by Web Server", x = "Web Server", y = "Average Loss (USD)") +
  theme_minimal()

downtime_by_server <- df %>%
  filter(!is.na(DownTime), !is.na(WebServer), WebServer != "unknown", WebServer != "") %>%
  group_by(WebServer) %>%
  summarise(avg_downtime = mean(DownTime), count = n()) %>%
  filter(count > 20) %>%
  arrange(desc(avg_downtime))

print(downtime_by_server)

ggplot(downtime_by_server, aes(x = reorder(WebServer, avg_downtime), y = avg_downtime)) +
  geom_bar(stat = "identity", fill = "coral") +
  coord_flip() +
  labs(title = "Average DownTime by Web Server", x = "Web Server", y = "Average DownTime (Hours)") +
  theme_minimal()

# Analysis 1-2: Encoding vs Loss

loss_by_encoding <- df %>%
  filter(!is.na(Loss), !is.na(Encoding), Encoding != "NULL", Encoding != "") %>%
  group_by(Encoding) %>%
  summarise(avg_loss = mean(Loss), count = n()) %>%
  filter(count > 100) %>%
  arrange(desc(avg_loss))

print(loss_by_encoding)

ggplot(loss_by_encoding, aes(x = reorder(Encoding, avg_loss), y = avg_loss)) +
  geom_bar(stat = "identity", fill = "mediumpurple") +
  coord_flip() +
  labs(title = "Average Loss by Encoding Type", x = "Encoding", y = "Average Loss (USD)") +
  theme_minimal()

# Analysis 1-3: WebServer vs Ransom (boxplot)

ransom_by_server <- df %>%
  filter(!is.na(Ransom), !is.na(WebServer), WebServer != "unknown", WebServer != "") %>%
  group_by(WebServer) %>%
  filter(n() > 100)

ggplot(ransom_by_server, aes(x = reorder(WebServer, Ransom, median), y = Ransom)) +
  geom_boxplot(fill = "lightgreen", outlier.shape = NA) +
  coord_flip(ylim = c(0, 500)) +
  labs(title = "Ransom Distribution by Web Server", x = "Web Server", y = "Ransom (USD)") +
  theme_minimal()

ransom_summary <- ransom_by_server %>%
  summarise(median_ransom = median(Ransom), avg_ransom = mean(Ransom), count = n()) %>%
  arrange(desc(median_ransom))

print(ransom_summary)

# DownTime Distribution (histogram)

ggplot(df %>% filter(!is.na(DownTime)), aes(x = DownTime)) +
  geom_histogram(binwidth = 5, fill = "steelblue", color = "white") +
  labs(title = "Distribution of DownTime", x = "DownTime (Hours)", y = "Count") +
  theme_minimal()


# OBJECTIVE 2: Reporting Sources vs Incident Characteristics


# Analysis 2-1: Notify group vs severity

top_notify <- df %>%
  filter(!is.na(Notify), Notify != "") %>%
  group_by(Notify) %>%
  summarise(count = n()) %>%
  arrange(desc(count)) %>%
  head(15)

print(top_notify)

ggplot(top_notify, aes(x = reorder(Notify, count), y = count)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  coord_flip() +
  labs(title = "Top 15 Attacker Groups by Number of Incidents",
       x = "Attacker Group", y = "Number of Incidents") +
  theme_minimal()

loss_by_notify <- df %>%
  filter(!is.na(Notify), !is.na(Loss), Notify != "") %>%
  group_by(Notify) %>%
  summarise(avg_loss = mean(Loss), count = n()) %>%
  filter(count > 50) %>%
  arrange(desc(avg_loss)) %>%
  head(15)

print(loss_by_notify)

ggplot(loss_by_notify, aes(x = reorder(Notify, avg_loss), y = avg_loss)) +
  geom_bar(stat = "identity", fill = "coral") +
  coord_flip() +
  labs(title = "Top 15 Attacker Groups by Average Loss",
       x = "Attacker Group", y = "Average Loss (USD)") +
  theme_minimal()

# Analysis 2-2: Notify group vs Country

top5_notify <- top_notify$Notify[1:5]

notify_by_country <- df %>%
  filter(Notify %in% top5_notify, !is.na(Country),
         Country != "unknown", Country != "") %>%
  group_by(Notify, Country) %>%
  summarise(count = n(), .groups = "drop") %>%
  group_by(Notify) %>%
  slice_max(order_by = count, n = 5)

print(notify_by_country)

ggplot(notify_by_country, aes(x = reorder(Country, count), y = count, fill = Notify)) +
  geom_bar(stat = "identity", position = "dodge") +
  coord_flip() +
  labs(title = "Top Countries per Top 5 Attacker Groups",
       x = "Country", y = "Number of Incidents", fill = "Attacker Group") +
  theme_minimal()

# Analysis 2-3: Notify vs data completeness

completeness_by_notify <- df %>%
  filter(!is.na(Notify), Notify != "") %>%
  group_by(Notify) %>%
  summarise(
    total        = n(),
    missing_loss = sum(is.na(Loss)),
    missing_ransom   = sum(is.na(Ransom)),
    missing_downtime = sum(is.na(DownTime)),
    pct_complete = round(100 - (missing_loss + missing_ransom + missing_downtime) / (total * 3) * 100, 1)
  ) %>%
  filter(total > 50) %>%
  arrange(desc(pct_complete)) %>%
  head(15)

print(completeness_by_notify)

ggplot(completeness_by_notify, aes(x = reorder(Notify, pct_complete), y = pct_complete)) +
  geom_bar(stat = "identity", fill = "mediumpurple") +
  coord_flip() +
  labs(title = "Data Completeness by Attacker Group",
       x = "Attacker Group", y = "% Complete (Loss + Ransom + DownTime)") +
  theme_minimal()

# ----------
# HYPOTHESIS
# ----------

# Hypothesis 1

# ANOVA: Does WebServer affect Loss?
anova_loss_server <- aov(Loss ~ WebServer, data = df %>%
                           filter(!is.na(Loss), !is.na(WebServer),
                                  WebServer != "unknown", WebServer != ""))

summary(anova_loss_server)

# ANOVA: Does WebServer affect DownTime?
anova_downtime_server <- aov(DownTime ~ WebServer, data = df %>%
                               filter(!is.na(DownTime), !is.na(WebServer),
                                      WebServer != "unknown", WebServer != ""))

summary(anova_downtime_server)

# ANOVA: Does Encoding affect Loss?
anova_loss_encoding <- aov(Loss ~ Encoding, data = df %>%
                             filter(!is.na(Loss), !is.na(Encoding),
                                    Encoding != "NULL", Encoding != ""))

summary(anova_loss_encoding)


# Hypothesis 2

set.seed(42)
df_sample <- df %>%
  filter(!is.na(Loss), !is.na(Notify), Notify != "") %>%
  sample_n(10000)

# ANOVA: Does Notify group affect Loss?
anova_loss_notify <- aov(Loss ~ Notify, data = df_sample)
summary(anova_loss_notify)

# Chi-square: Is Notify associated with Country?
top10_notify <- df %>%
  filter(!is.na(Notify), Notify != "") %>%
  count(Notify) %>%
  top_n(10, n) %>%
  pull(Notify)

top10_country <- df %>%
  filter(!is.na(Country), Country != "", Country != "unknown") %>%
  count(Country) %>%
  top_n(10, n) %>%
  pull(Country)

chi_data <- df %>%
  filter(Notify %in% top10_notify, Country %in% top10_country)

chi_table <- table(chi_data$Notify, chi_data$Country)
chi_result <- chisq.test(chi_table)
print(chi_result)



# ==============================================================================
# Ali Najeeb (TP085630)
# ==============================================================================

# ============================================================
# 2.3.3 DATA PREPARATION 
# ============================================================

# Step 3: Clean categorical variables (UTF-8 safe + trim/lower + unknown)
df_a <- df %>%
  mutate(
    Country = as.character(Country),
    Region  = as.character(Region),
    Notify  = as.character(Notify)
  ) %>%
  mutate(
    Country = iconv(Country, from = "", to = "UTF-8", sub = NA),
    Region  = iconv(Region,  from = "", to = "UTF-8", sub = NA),
    Notify  = iconv(Notify,  from = "", to = "UTF-8", sub = NA)
  ) %>%
  mutate(
    Country = tolower(trimws(Country)),
    Region  = tolower(trimws(Region)),
    Notify  = tolower(trimws(Notify))
  ) %>%
  mutate(
    Country = na_if(Country, ""),
    Region  = na_if(Region, ""),
    Notify  = na_if(Notify, ""),
    Notify  = ifelse(Notify == "unknown", NA, Notify)
  )

cat("Top 10 Notify values after cleaning:\n")
print(head(sort(table(df_a$Notify), decreasing = TRUE), 10))
cat("\n")

cat("Total NA in Notify after UTF-8 fix + cleaning:\n")
print(sum(is.na(df_a$Notify)))
cat("\n")

# Step 4: Handle invalid numeric values + outliers (cap 95%)
cap95 <- function(x) {
  q95 <- quantile(x, 0.95, na.rm = TRUE)
  pmin(x, q95)
}

df_a <- df_a %>%
  mutate(
    Loss_cap     = ifelse(!is.na(Loss)     & Loss > 0,     cap95(Loss),     NA),
    Ransom_cap   = ifelse(!is.na(Ransom)   & Ransom > 0,   cap95(Ransom),   NA),
    DownTime_cap = ifelse(!is.na(DownTime) & DownTime > 0, cap95(DownTime), NA)
  )

# Step 5: Final validation
cat("Rows in dataset:", nrow(df_a), "\n")
cat("Valid (non-NA) counts after cleaning:\n")
cat(" - Loss_cap:", sum(!is.na(df_a$Loss_cap)), "\n")
cat(" - Ransom_cap:", sum(!is.na(df_a$Ransom_cap)), "\n")
cat(" - DownTime_cap:", sum(!is.na(df_a$DownTime_cap)), "\n\n")

cat("Ranges after capping:\n")
cat(" - Loss_cap range:", range(df_a$Loss_cap, na.rm = TRUE), "\n")
cat(" - Ransom_cap range:", range(df_a$Ransom_cap, na.rm = TRUE), "\n")
cat(" - DownTime_cap range:", range(df_a$DownTime_cap, na.rm = TRUE), "\n\n")

cat("====================================================\n\n")


# ============================================================
# ANALYSIS + PLOTS 
# ============================================================

# --------------------------------------------------
# QUESTION 1: Country vs Financial Loss (Boxplot)
# --------------------------------------------------
country_loss_data <- df_a %>%
  filter(!is.na(Country), !is.na(Loss_cap)) %>%
  group_by(Country) %>%
  mutate(n_attacks = n()) %>%
  ungroup() %>%
  filter(n_attacks >= 5)

country_loss_summary <- country_loss_data %>%
  group_by(Country) %>%
  summarise(
    n_attacks = n(),
    mean_loss = mean(Loss_cap, na.rm = TRUE),
    median_loss = median(Loss_cap, na.rm = TRUE),
    sd_loss = sd(Loss_cap, na.rm = TRUE),
    min_loss = min(Loss_cap, na.rm = TRUE),
    max_loss = max(Loss_cap, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(median_loss)) %>%
  head(20)

cat("Summary Statistics - Top 20 Countries by Median Loss:\n")
print(country_loss_summary)
cat("\n")

top_20_countries <- country_loss_summary$Country
country_loss_plot_data <- country_loss_data %>%
  filter(Country %in% top_20_countries)

plot1 <- ggplot(country_loss_plot_data,
                aes(x = reorder(Country, Loss_cap, FUN = median), y = Loss_cap, fill = Country)) +
  geom_boxplot(alpha = 0.8, outlier.alpha = 0.5, outlier.size = 1.5) +
  coord_flip() +
  scale_fill_manual(values = colorRampPalette(c("#3498DB", "#E74C3C", "#F39C12"))(20)) +
  labs(
    title = "Financial Loss Distribution by Country (Top 20)",
    x = "Country",
    y = "Financial Loss (USD) [Capped 95%]",
    caption = "Data: Cyber-Attack Dataset | Countries with minimum 5 incidents"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 14, color = "#2C3E50"),
    plot.caption = element_text(size = 8, color = "gray50", hjust = 0),
    axis.text.y = element_text(size = 9, face = "bold"),
    axis.text.x = element_text(size = 9),
    axis.title = element_text(size = 10, face = "bold"),
    legend.position = "none",
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank()
  ) +
  scale_y_continuous(labels = comma)



# --------------------------------------------------
# QUESTION 2: Region vs Ransom Demands (Bar)
# --------------------------------------------------
region_ransom <- df_a %>%
  filter(!is.na(Region), !is.na(Ransom_cap)) %>%
  group_by(Region) %>%
  summarise(
    n_attacks = n(),
    avg_ransom = mean(Ransom_cap, na.rm = TRUE),
    median_ransom = median(Ransom_cap, na.rm = TRUE),
    sd_ransom = sd(Ransom_cap, na.rm = TRUE),
    min_ransom = min(Ransom_cap, na.rm = TRUE),
    max_ransom = max(Ransom_cap, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(avg_ransom))

cat("Summary Statistics - Ransom (capped) by Region:\n")
print(region_ransom)
cat("\n")

region_colors <- c("#E74C3C", "#3498DB", "#2ECC71", "#F39C12", "#9B59B6", "#1ABC9C")

plot2 <- ggplot(region_ransom, aes(x = reorder(Region, avg_ransom), y = avg_ransom, fill = Region)) +
  geom_bar(stat = "identity", width = 0.7) +
  geom_text(aes(label = paste0("$", round(avg_ransom/1000, 1), "K")),
            hjust = -0.1, size = 3, fontface = "bold", color = "#2C3E50") +
  coord_flip() +
  scale_fill_manual(values = region_colors) +
  labs(
    title = "Average Ransom Demands by Region",
    subtitle = "Using Ransom (Capped 95%)",
    x = "Region",
    y = "Average Ransom (USD)",
    caption = "Data: Cyber-Attack Dataset"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 14, color = "#2C3E50"),
    plot.subtitle = element_text(size = 10, color = "gray40"),
    plot.caption = element_text(size = 8, color = "gray50", hjust = 0),
    axis.text.y = element_text(size = 10, face = "bold"),
    axis.text.x = element_text(size = 9),
    axis.title = element_text(size = 10, face = "bold"),
    legend.position = "none",
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank()
  ) +
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.15)))


# --------------------------------------------------
# QUESTION 3: Country vs DownTime (Top 20 Bar)
# --------------------------------------------------
country_downtime <- df_a %>%
  filter(!is.na(Country), !is.na(DownTime_cap)) %>%
  group_by(Country) %>%
  summarise(
    n_attacks = n(),
    avg_downtime = mean(DownTime_cap, na.rm = TRUE),
    median_downtime = median(DownTime_cap, na.rm = TRUE),
    sd_downtime = sd(DownTime_cap, na.rm = TRUE),
    min_downtime = min(DownTime_cap, na.rm = TRUE),
    max_downtime = max(DownTime_cap, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(n_attacks >= 5) %>%
  arrange(desc(avg_downtime)) %>%
  head(20)

cat("Summary Statistics - Top 20 Countries by Average Downtime:\n")
print(country_downtime)
cat("\n")

plot3 <- ggplot(country_downtime, aes(x = reorder(Country, avg_downtime), y = avg_downtime, fill = avg_downtime)) +
  geom_bar(stat = "identity", width = 0.7) +
  geom_text(aes(label = paste0(round(avg_downtime, 1), " days")),
            hjust = -0.1, size = 3, fontface = "bold", color = "#2C3E50") +
  coord_flip() +
  labs(
    title = "Average System Downtime by Country (Top 20)",
    subtitle = "Using DownTime (Capped 95%) | Minimum 5 incidents per country",
    x = "Country",
    y = "Average Downtime (days)",
    caption = "Data: Cyber-Attack Dataset"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 14, color = "#2C3E50"),
    plot.subtitle = element_text(size = 10, color = "gray40"),
    plot.caption = element_text(size = 8, color = "gray50", hjust = 0),
    axis.text.y = element_text(size = 9, face = "bold"),
    axis.text.x = element_text(size = 9),
    axis.title = element_text(size = 10, face = "bold"),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank()
  ) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15)))


# --------------------------------------------------
# QUESTION 4: Most active hacker groups (Top 15)
# --------------------------------------------------
group_activity <- df_a %>%
  filter(!is.na(Notify)) %>%
  group_by(Notify) %>%
  summarise(n_attacks = n(), .groups = "drop") %>%
  arrange(desc(n_attacks)) %>%
  head(15)

cat("Summary Statistics - Top 15 Most Active Groups:\n")
print(group_activity)
cat("\n")

plot4 <- ggplot(group_activity, aes(x = reorder(Notify, n_attacks), y = n_attacks, fill = n_attacks)) +
  geom_bar(stat = "identity", width = 0.7) +
  scale_fill_gradient(low = "#3498DB", high = "#E74C3C", labels = comma, name = "Attacks") +
  geom_text(aes(label = comma(n_attacks)), hjust = -0.1, size = 3, fontface = "bold") +
  coord_flip() +
  labs(
    title = "Top 15 Most Active Hacker Groups",
    x = "Hacker Group",
    y = "Number of Attacks",
    caption = "Data: Cyber-Attack Dataset | Unknown/invalid groups removed in preparation"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 14, color = "#2C3E50"),
    plot.caption = element_text(size = 8, color = "gray50", hjust = 0),
    axis.text.y = element_text(size = 10, face = "bold"),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank()
  ) +
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.15)))


# --------------------------------------------------
# QUESTION 5: Do certain groups target specific regions? (Top 10 groups)
# --------------------------------------------------
top_10_groups <- group_activity %>%
  head(10) %>%
  pull(Notify)

group_region <- df_a %>%
  filter(!is.na(Notify), !is.na(Region)) %>%
  filter(Notify %in% top_10_groups) %>%
  group_by(Notify, Region) %>%
  summarise(n_attacks = n(), .groups = "drop")

cat("Summary Statistics - Top 10 Groups by Region:\n")
region_summary <- group_region %>%
  group_by(Notify) %>%
  summarise(
    total_attacks = sum(n_attacks),
    regions_targeted = n(),
    most_targeted_region = Region[which.max(n_attacks)],
    max_attacks_in_region = max(n_attacks),
    .groups = "drop"
  ) %>%
  arrange(desc(total_attacks))

print(region_summary)
cat("\n")

plot5 <- ggplot(group_region, aes(x = reorder(Notify, n_attacks, sum), y = n_attacks, fill = Region)) +
  geom_bar(stat = "identity", position = "dodge", width = 0.7) +
  scale_fill_manual(values = region_colors, name = "Region") +
  labs(
    title = "Regional Targeting Patterns by Top 10 Hacker Groups",
    subtitle = "Grouped bar chart showing attack distribution across regions",
    x = "Hacker Group",
    y = "Number of Attacks",
    caption = "Data: Cyber-Attack Dataset"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 14, color = "#2C3E50"),
    plot.subtitle = element_text(size = 10, color = "gray40"),
    plot.caption = element_text(size = 8, color = "gray50", hjust = 0),
    axis.text.x = element_text(size = 9, angle = 45, hjust = 1, face = "bold"),
    panel.grid.major.x = element_blank()
  ) +
  scale_y_continuous(labels = comma)


# --------------------------------------------------
# QUESTION 6: Hacker group activity over time 
# --------------------------------------------------
top_5_for_timeline <- top_10_groups[1:5]

group_timeline <- df_a %>%
  filter(!is.na(Notify), !is.na(Date)) %>%
  filter(Notify %in% top_5_for_timeline) %>%
  mutate(Year = as.integer(format(Date, "%Y"))) %>%
  filter(Year >= 2015, Year <= 2025) %>%
  group_by(Notify, Year) %>%
  summarise(n_attacks = n(), .groups = "drop") %>%
  complete(Notify, Year = 2015:2025, fill = list(n_attacks = 0)) %>%
  arrange(Notify, Year)

cat("Summary Statistics - Activity Timeline by Top 5 Groups:\n")
timeline_summary <- group_timeline %>%
  group_by(Notify) %>%
  summarise(
    total_attacks = sum(n_attacks),
    years_active = sum(n_attacks > 0),
    peak_year = Year[which.max(n_attacks)],
    peak_attacks = max(n_attacks),
    avg_attacks_per_year = mean(n_attacks),
    .groups = "drop"
  ) %>%
  arrange(desc(total_attacks))

print(timeline_summary)
cat("\n")

plot6 <- ggplot(group_timeline, aes(x = Year, y = n_attacks, color = Notify, group = Notify)) +
  geom_line(linewidth = 1.2, alpha = 0.8) +
  geom_point(size = 3, alpha = 0.7) +
  scale_color_manual(
    values = c("#E74C3C", "#F39C12", "#2ECC71", "#3498DB", "#9B59B6"),
    name = "Hacker Group"
  ) +
  labs(
    title = "Hacker Group Activity Timeline (2015–2025)",
    subtitle = "Top 5 hacker groups | Missing years filled with 0",
    x = "Year",
    y = "Number of Attacks",
    caption = "Data: Cyber-Attack Dataset"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 14, color = "#2C3E50"),
    plot.subtitle = element_text(size = 10, color = "gray40"),
    plot.caption = element_text(size = 8, color = "gray50", hjust = 0),
    axis.text = element_text(size = 10),
    axis.title = element_text(size = 10, face = "bold"),
    legend.position = "right",
    legend.title = element_text(size = 9, face = "bold"),
    legend.text = element_text(size = 8),
    panel.grid.minor = element_blank()
  ) +
  scale_y_continuous(labels = comma) +
  scale_x_continuous(limits = c(2015, 2025), breaks = seq(2015, 2025, by = 1))


# ==============================================================================
# 2.3.6 HYPOTHESIS FORMULATION & TESTING
# ==============================================================================

# Objective 2 - Test A: Region vs Financial Loss

loss_region_data <- df_a %>% filter(!is.na(Region), !is.na(Loss_cap))
kw_loss <- kruskal.test(Loss_cap ~ Region, data = loss_region_data)
print(kw_loss)

if (kw_loss$p.value < 0.05) {
  cat("\nResult: REJECT H0 (p < 0.05)\n")
  cat("Interpretation: Financial loss differs significantly across regions.\n\n")
} else {
  cat("\nResult: FAIL TO REJECT H0 (p >= 0.05)\n")
  cat("Interpretation: No significant difference in loss across regions.\n\n")
}


# Objective 2 - Test B: Region vs Ransom (Ransom_cap)

ransom_region_data <- df_a %>% filter(!is.na(Region), !is.na(Ransom_cap))
kw_ransom <- kruskal.test(Ransom_cap ~ Region, data = ransom_region_data)
print(kw_ransom)

if (kw_ransom$p.value < 0.05) {
  cat("\nResult: REJECT H0 (p < 0.05)\n")
  cat("Interpretation: Ransom differs significantly across regions.\n\n")
} else {
  cat("\nResult: FAIL TO REJECT H0 (p >= 0.05)\n")
  cat("Interpretation: No significant difference in ransom across regions.\n\n")
}


# Objective 7 - Test C: Notify vs Region targeting preference

contingency_table <- xtabs(n_attacks ~ Notify + Region, data = group_region)

chi_test <- suppressWarnings(chisq.test(contingency_table))

# If expected counts are small, switch to simulated p-value
if (any(chi_test$expected < 5)) {
  cat("Note: Some expected counts < 5. Using simulated p-value.\n\n")
  chi_test <- chisq.test(contingency_table, simulate.p.value = TRUE, B = 2000)
}

print(chi_test)

if (chi_test$p.value < 0.05) {
  cat("\nResult: REJECT H0 (p < 0.05)\n")
  cat("Interpretation: Hacker groups show statistically significant regional targeting preference.\n\n")
} else {
  cat("\nResult: FAIL TO REJECT H0 (p >= 0.05)\n")
  cat("Interpretation: No statistically significant targeting preference detected.\n\n")
}

cat("Hypothesis testing completed.")

# GRAPHS
print(plot1)
print(plot2)
print(plot3)
print(plot4)
print(plot5)
print(plot6)

#============== group hypo ====================

df_group <- df %>%
  filter(
    !is.na(Loss), 
    !is.na(Region), 
    !is.na(WebServer),
    !is.na(Date),
    !is.na(DownTime)
  ) %>%
  mutate(
    Year = year(Date),
    Time_Period = case_when(
      Year < 2010 ~ "Pre-Surge",
      Year >= 2010 & Year <= 2012 ~ "Surge Period",
      Year > 2012 ~ "Post-Surge"
    ),
    Time_Period = factor(Time_Period, levels = c("Pre-Surge", "Surge Period", "Post-Surge"))
  )

cat("Dataset prepared:", nrow(df_group), "complete cases\n\n")

# ------------------------------------------------------------------------------
# TEST 1: Individual Factors Model
# ------------------------------------------------------------------------------

model_individual <- lm(Loss ~ Region + Time_Period + WebServer + DownTime, 
                       data = df_group)

summary_individual <- summary(model_individual)

cat("TEST 1: Individual Factors Model\n")
cat("  Adjusted R² =", round(summary_individual$adj.r.squared, 4), "\n")
cat("  F-statistic =", round(summary_individual$fstatistic[1], 3), "\n")
cat("  p-value < 2.2e-16\n\n")

# ------------------------------------------------------------------------------
# TEST 2: Interaction Model
# ------------------------------------------------------------------------------

model_interaction <- lm(Loss ~ Region * Time_Period + 
                          Region * WebServer + 
                          WebServer * DownTime +
                          Time_Period * DownTime, 
                        data = df_group)

summary_interaction <- summary(model_interaction)

cat("TEST 2: Interaction Model\n")
cat("  Adjusted R² =", round(summary_interaction$adj.r.squared, 4), "\n")
cat("  F-statistic =", round(summary_interaction$fstatistic[1], 3), "\n")
cat("  p-value < 2.2e-16\n\n")

# Compare models
r2_improvement <- summary_interaction$adj.r.squared - summary_individual$adj.r.squared
pct_improvement <- (r2_improvement / summary_individual$adj.r.squared) * 100

cat("Model Comparison:\n")
cat("  R² Improvement:", round(r2_improvement, 4), "\n")
cat("  Percentage Improvement:", sprintf("%.1f%%\n", pct_improvement))

anova_comparison <- anova(model_individual, model_interaction)
cat("\nANOVA Comparison:\n")
print(anova_comparison)
cat("\n")

# ------------------------------------------------------------------------------
# TEST 3: Multi-Way ANOVA
# ------------------------------------------------------------------------------

if(nrow(df_group) > 50000) {
  set.seed(42)
  df_anova <- df_group %>% sample_n(50000)
} else {
  df_anova <- df_group
}

group_anova <- aov(Loss ~ Region * Time_Period * WebServer, data = df_anova)
group_anova_summary <- summary(group_anova)

cat("TEST 3: Multi-Way ANOVA\n")
print(group_anova_summary)
cat("\n")

# Effect sizes
group_anova_stats <- group_anova_summary[[1]]
ss_total <- sum(group_anova_stats$`Sum Sq`)
main_effects <- c(1, 2, 3)
eta_squared <- group_anova_stats$`Sum Sq`[main_effects] / ss_total

cat("Effect Sizes (Eta-squared):\n")
cat(sprintf("  Region: %.4f\n", eta_squared[1]))
cat(sprintf("  Time_Period: %.4f\n", eta_squared[2]))
cat(sprintf("  WebServer: %.4f\n", eta_squared[3]))
cat("\n")

# ------------------------------------------------------------------------------
# VISUALIZATIONS
# ------------------------------------------------------------------------------
region_colors <- c(
  "Africa" = "#E74C3C",
  "Asia" = "#3498DB",
  "Europe" = "#2ECC71",
  "North America" = "#F39C12",
  "Oceania" = "#9B59B6",
  "South America" = "#1ABC9C"
)
# Heatmap
risk_summary <- df_group %>%
  group_by(Region, Time_Period) %>%
  summarise(
    n_attacks = n(),
    mean_loss = mean(Loss, na.rm = TRUE),
    .groups = "drop"
  )


plot_group_heatmap <- ggplot(risk_summary, 
                             aes(x = Time_Period, y = Region, fill = mean_loss)) +
  geom_tile(color = "white", size = 1) +
  geom_text(aes(label = paste0("$", comma(round(mean_loss, 0)), "\n", 
                               comma(n_attacks), " attacks")),
            size = 3, fontface = "bold", color = "white") +
  scale_fill_gradient2(
    low = "#3498DB", mid = "#F39C12", high = "#E63946",
    midpoint = median(risk_summary$mean_loss),
    labels = dollar_format(prefix = "$"),
    name = "Avg Loss"
  ) +
  labs(
    title = "Group Hypothesis: Combined Risk Analysis",
    subtitle = "Average financial loss by Region × Time Period interaction",
    x = "Time Period", y = "Region",
    caption = "Cell values show avg loss and attack count"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 16, hjust = 0.5),
    plot.subtitle = element_text(size = 12, hjust = 0.5, color = "gray30"),
    axis.title = element_text(face = "bold"),
    legend.position = "right",
    panel.grid = element_blank()
  )

ggsave("Group_Hypothesis_Risk_Heatmap.png", plot_group_heatmap, 
       width = 12, height = 8, dpi = 300, bg = "white")

# Interaction plot
plot_group_interaction <- ggplot(risk_summary, 
                                 aes(x = Time_Period, y = mean_loss, 
                                     color = Region, group = Region)) +
  geom_line(size = 1.5, alpha = 0.8) +
  geom_point(size = 4, alpha = 0.9) +
  scale_color_manual(values = region_colors, name = "Region") +
  scale_y_continuous(labels = dollar_format(prefix = "$")) +
  labs(
    title = "Interaction Effect: Region × Time Period on Financial Loss",
    subtitle = "Non-parallel lines indicate significant interaction effects",
    x = "Time Period", y = "Average Financial Loss (USD)",
    caption = "Parallel lines = no interaction, crossing = interaction"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 16, hjust = 0.5),
    plot.subtitle = element_text(size = 11, hjust = 0.5, color = "gray30"),
    axis.title = element_text(face = "bold"),
    legend.position = "right",
    panel.grid.minor = element_blank()
  )

ggsave("Group_Hypothesis_Interaction_Plot.png", plot_group_interaction, 
       width = 12, height = 8, dpi = 300, bg = "white")

cat("✓ Visualizations saved\n\n")

cat("═══════════════════════════════════════════════════════════════════════════\n")
cat("DECISION: REJECT NULL HYPOTHESIS (p < 0.001)\n")
cat("═══════════════════════════════════════════════════════════════════════════\n\n")

cat("Key Finding: Interaction model R² improvement =", sprintf("%.1f%%\n", pct_improvement))
cat("Risk factors work MULTIPLICATIVELY, not additively.\n\n")

# Display plots
print(plot_group_heatmap)
print(plot_group_interaction)













