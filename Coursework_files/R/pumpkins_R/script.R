library(tidyverse)

# pumpkins <- read.csv("pumpkins_07.csv")
# head(pumpkins)
# Hard coded

INPUT_CSV <- "pumpkins_07.csv"
OUTPUT_FILTERED <- "filtered_pumpkins.csv"

THREE_COUNTRIES <- c("Germany", "Italy", "Canada")


load_data <- function(filename) {
  pumpkins <- read.csv(filename)
  required_columns <- c(
    "id",
    "weight_lbs",
    "city",
    "state_prov",
    "country",
    "est_weight",
    "variety"
  )
  
  missing <- setdiff(required_columns, names(pumpkins))

# setdiff gives the required columns that are not in the file
    
  if (length(missing) > 0) {
    stop(
      paste(
        "Missing required columns:",
        paste(missing, collapse = ", ")
      )
    )
  }
  
  return(pumpkins)
}

lbs_to_kg <- function(x){
  y <- x*0.45359237
  return(y)
}

filter_pumpkins <- function(pumpkins) {
  
  filtered_pumpkins <- (pumpkins %>%
                          filter(country %in% THREE_COUNTRIES))

# %in% checks whether each country is in the THREE_COUNTRIES list
    
  return(filtered_pumpkins)
}

summary_pumpkins <- function(pumpkins) {
  
  pumpkins %>%
    group_by(country) %>%
    summarise(
      mean_weight = mean(weight_lbs, na.rm = TRUE),
      .groups = "drop"
    )                                   
}

# na.rm = TRUE ignores missing weights
# .groups = "drop" removes the grouping afterwards so it doesn't affect later steps

summary_2 <- function(filtered_pumpkins) {
  
  filtered_pumpkins %>%
    select(country, variety, weight_lbs) %>%
    group_by(variety, country) %>%
    summarise(
      mean_weight = mean(weight_lbs, na.rm = TRUE),
      .groups = "drop")                   
}

pumpkins <- load_data(INPUT_CSV)


pumpkins %>%
  select(weight_lbs, variety, country, state_prov, id) %>%
  arrange(desc(weight_lbs)) %>%
  head(5)


pumpkins$weight_kg <- lbs_to_kg(pumpkins$weight_lbs)


#ERROR:
#pumpkins$weight_class <- if (pumpkins$weight_lbs <480) {
#  print("light")
#} else if (pumkins$weight_lbs < 950) {
#  print("medium") 
#} else {
#  print("heavy")
#}

pumpkins$weight_class <- case_when(pumpkins$weight_lbs < 480 ~ 'light',
                                   pumpkins$weight_lbs < 950 ~ 'medium',
                                   TRUE ~ 'heavy')


ggplot(aes(x = est_weight, y = weight_lbs, colour = weight_class), data = pumpkins) +
  geom_point(size = 0.5) +
  geom_abline() +
  scale_color_manual(values = c("light" = "darkblue", "medium" = "pink", "heavy" = "purple")) +
  labs( 
    x = "Estimated Weight (lbs)",
    y = "Actual Weight (lbs)",       
    colour = "Weight Class"
  ) +
  theme(panel.background = element_blank(),
        panel.border = element_rect(colour = "grey", fill = NA),
        panel.grid.major.x = element_line(colour = "grey"),
        panel.grid.minor = element_blank(),
        panel.grid.major.y = element_line(colour = "grey")
  )


filtered_pumpkins <- filter_pumpkins(pumpkins)

write.csv(
  filtered_pumpkins,
  OUTPUT_FILTERED,
  row.names = FALSE
)


country_means <- summary_pumpkins(filtered_pumpkins)             
top_country <- country_means %>%                                 
  filter(mean_weight == max(mean_weight)) %>%
  select(country)


variety_means <- summary_2(filtered_pumpkins)                    
lowest <- variety_means %>%                                      
  filter(mean_weight == min(mean_weight))


ggplot(aes(x = country, y = weight_lbs), data = filtered_pumpkins) +
  geom_boxplot(fill = "lightblue3") +
  labs(x = "Country", y = "Weight (lbs)") +
  theme(
    panel.grid = element_blank(),
    panel.background = element_blank(),
    panel.border = element_rect(colour = "black", fill = NA),
    axis.text.x = element_text(angle = 30, hjust = 1, size = 10, colour = "black"),
    axis.text.y = element_text(colour = "black", size = 10),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_line(colour = "grey90")
  )


ggplot(filtered_pumpkins, aes(x = country, y = weight_lbs, fill=country)) +
  geom_boxplot() +
  facet_wrap(~variety) +
  scale_fill_manual(values=c("lightblue2", "pink3", "purple3"))+
  theme(axis.text.x = element_blank()) +
  labs(x = "Country", y = "Weight (lbs)")


#ANSWERS
cat("\nCountry means:\n")
print(country_means)
cat("\nCountry with heaviest mean pumpkin weight:\n")
print(top_country)

cat("\nMean weight per variety and country:\n")
print(variety_means)
cat("\nVariety and country with the lowest mean weight:\n")
print(lowest)
