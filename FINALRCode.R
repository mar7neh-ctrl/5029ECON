# ECON 5029 GROUP PROJECT - GROUP 3, Marine Hunanyan, Aaron Eliscu, Jake East
options(scipen=999)
# if not installed yet unhashtag these! 
# install.packages('readr')
# install.packages('dplyr')
# install.packages('ggplot2')
# install.packages('sandwich')
# install.packages('lmtest')
# install.packages('car')

library(readr)
library(dplyr)
library(ggplot2)
library(sandwich)
library(lmtest)
library(car)

if (dir.exists("~/Downloads")) setwd("~/Downloads")
raw <- read_csv("listings.csv", show_col_types = FALSE)


# SLIDE 2: PROJECT OBJECTIVE AND DATA DESCRIPTION

# Data cleaning
n_raw <- nrow(raw)

airbnb <- raw %>%
  mutate(
    price = parse_number(price),
    bathrooms = if_else(grepl("half-bath", bathrooms_text, ignore.case = TRUE), "0.5", bathrooms_text),
    bathrooms = parse_number(bathrooms),
    shared_bath = factor(if_else(grepl("shared", bathrooms_text, ignore.case = TRUE), "Shared", "Not shared")),
    superhost = factor(host_is_superhost, labels = c("No", "Yes")),
    neighborhood = neighbourhood_cleansed
  ) %>%
  filter(
    minimum_nights < 30,
    room_type %in% c("Entire home/apt", "Private room"),
    !is.na(price), price > 0, price <= 2000
  ) %>%
  select(price, accommodates, bedrooms, bathrooms, shared_bath, room_type,
         neighborhood, superhost, number_of_reviews, review_scores_rating) %>%
  na.omit() %>%
  add_count(neighborhood) %>%
  mutate(neighborhood = if_else(n < 30, "Other", neighborhood)) %>%
  select(-n)



# Cleaning steps
step1 <- raw %>% mutate(price = parse_number(price)) %>% filter(minimum_nights < 30)
step2 <- step1 %>% filter(room_type %in% c("Entire home/apt", "Private room"))
step3 <- step2 %>% filter(!is.na(price))
step4 <- step3 %>% filter(price <= 2000)
c(raw = n_raw, nights = nrow(step1), room = nrow(step2), price = nrow(step3), under2000 = nrow(step4), final = nrow(airbnb))
c(no_price = nrow(step2) - nrow(step3), over2000 = nrow(step3) - nrow(step4), no_rating = nrow(step4) - nrow(airbnb))

# Data description
dim(airbnb)
median(airbnb$price)
mean(airbnb$price)
quantile(airbnb$price, c(0.25, 0.75))
round(prop.table(table(airbnb$room_type)) * 100)
round(prop.table(table(airbnb$shared_bath)) * 100, 1)
round(prop.table(table(airbnb$superhost)) * 100, 1)
sapply(airbnb[c("accommodates", "bedrooms", "bathrooms", "number_of_reviews", "review_scores_rating")], median)
n_distinct(airbnb$neighborhood)
names(which.max(table(airbnb$neighborhood)))


# SLIDE 3: DATA VISUALIZATION AND EMERGING INSIGHTS
ink   <- "#1E2127"
coral <- "#E0525A"
teal  <- "#0F6F67"
grey  <- "#9AA0A8"
slide_theme <- theme_minimal(base_size = 16) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.y = element_blank())

q <- quantile(airbnb$price, c(0.25, 0.75))
nbhd <- airbnb %>%
  filter(neighborhood != "Other") %>%
  group_by(neighborhood) %>%
  summarise(median_price = median(price), listings = n()) %>%
  arrange(desc(median_price))
by_room <- airbnb %>% group_by(room_type) %>% summarise(median_price = median(price), listings = n())
by_bed  <- airbnb %>% group_by(bedrooms = pmin(bedrooms, 4)) %>%
  summarise(median_price = median(price), listings = n())
print(by_room)
print(by_bed)
print(nbhd, n = 30)
head(nbhd, 1)
tail(nbhd, 1)
round(max(nbhd$median_price) / min(nbhd$median_price), 1)

# Chart 1: Price distribution
p1_slide <- ggplot(airbnb, aes(price)) +
  annotate("rect", xmin = q[1], xmax = q[2], ymin = -Inf, ymax = Inf, alpha = 0.12, fill = ink) +
  geom_histogram(bins = 40, fill = coral, color = "white") +
  geom_vline(xintercept = median(airbnb$price), color = ink, linewidth = 1) +
  geom_vline(xintercept = mean(airbnb$price), color = teal, linewidth = 1, linetype = "dashed") +
  annotate("text", x = median(airbnb$price) / 1.06, y = Inf, vjust = 1.5, hjust = 1,
           label = "Typical $310", fontface = "bold", size = 5) +
  annotate("text", x = mean(airbnb$price) * 1.06, y = Inf, vjust = 1.5, hjust = 0,
           label = "Average $419", fontface = "bold", size = 5, color = teal) +
  scale_x_log10(labels = function(x) paste0("$", x)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(x = "Nightly price (log scale)", y = "Listings per bar") + slide_theme

# Chart 2: Median price by bedrooms
p_bed <- ggplot(by_bed, aes(factor(bedrooms, levels = 0:4, labels = c("Studio", "1", "2", "3", "4+")),
                            median_price)) +
  geom_col(fill = coral, width = 0.65) +
  geom_text(aes(label = paste0("$", floor(median_price + 0.5))), vjust = -0.4, fontface = "bold", size = 5) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.2))) +
  labs(x = "Bedrooms (median nightly price in USD)", y = NULL) + slide_theme

# Chart 3: Neighborhoods
sel <- data.frame(
  name = c(head(nbhd$neighborhood, 3), "All listings (city median)", tail(nbhd$neighborhood, 1)),
  med  = c(head(nbhd$median_price, 3), median(airbnb$price), tail(nbhd$median_price, 1)),
  grp  = c("hi", "hi", "hi", "city", "lo"))
p2_slide <- ggplot(sel, aes(med, reorder(name, med), fill = grp)) +
  geom_col(width = 0.65, show.legend = FALSE) +
  geom_text(aes(label = paste0("$", round(med))), hjust = -0.15, fontface = "bold", size = 5) +
  scale_fill_manual(values = c(hi = coral, city = grey, lo = teal)) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.25))) +
  labs(x = "Median nightly price (USD)", y = NULL) + slide_theme

print(p1_slide)
print(p_bed)
print(p2_slide)
ggsave("slide3_price_distribution.png", p1_slide, width = 6.61, height = 3.2, dpi = 300, bg = "white")
ggsave("slide3_bedrooms.png",           p_bed,    width = 6.61, height = 3.2, dpi = 300, bg = "white")
ggsave("slide3_neighborhoods.png",      p2_slide, width = 6.61, height = 3.2, dpi = 300, bg = "white")

# Early signals
by_bath   <- airbnb %>% group_by(shared_bath) %>% summarise(median_price = median(price))
by_host   <- airbnb %>% group_by(superhost) %>% summarise(median_price = median(price))
by_rating <- airbnb %>% group_by(top_rated = review_scores_rating >= 4.95) %>%
  summarise(median_price = median(price), listings = n())
per_guest <- airbnb %>% filter(accommodates %in% c(2, 4)) %>% group_by(accommodates) %>%
  summarise(price_per_guest = median(price / accommodates))
guests_by_room <- airbnb %>% group_by(room_type) %>% summarise(median_guests = median(accommodates))
print(by_bath)
print(by_host)
print(by_rating)
print(per_guest)
print(guests_by_room)

# Studio and one-bedroom comparison
round(100 * mean(airbnb$room_type[airbnb$bedrooms == 0] == "Entire home/apt"))
round(100 * mean(airbnb$room_type[airbnb$bedrooms == 1] == "Entire home/apt"))
median(airbnb$price[airbnb$bedrooms == 0 & airbnb$room_type == "Entire home/apt"])
median(airbnb$price[airbnb$bedrooms == 1 & airbnb$room_type == "Entire home/apt"])


# SLIDE 4: REGRESSION RESULTS AND KEY FINDINGS

# Models
# Size-only model
model_size <- lm(log(price) ~ accommodates + bedrooms + bathrooms, data = airbnb)

# Model 1
model <- lm(log(price) ~ accommodates + bedrooms + bathrooms + shared_bath + room_type +
              neighborhood + superhost + number_of_reviews + review_scores_rating,
            data = airbnb)
coeftest(model, vcov = vcovHC(model, type = "HC1"))

# Model 2
model2 <- lm(log(price) ~ accommodates + bedrooms * room_type + bathrooms + shared_bath +
               neighborhood + superhost + number_of_reviews + review_scores_rating,
             data = airbnb)

# Model 3
model3 <- lm(log(price) ~ bedrooms + accommodates + room_type + shared_bath +
                    superhost + review_scores_rating + neighborhood,
                  data = airbnb)
model_final <- model
summary(model_final)

# Robust standard errors and confidence intervals
vc <- vcovHC(model_final, type = "HC1")
coeftest(model_final, vcov = vc)
ci <- coefci(model_final, vcov = vc)

key <- c("bedrooms", "accommodates", "bathrooms", "room_typePrivate room", "shared_bathShared",
         "superhostYes", "number_of_reviews", "review_scores_rating")
lab <- c("Each extra bedroom", "Each extra guest accommodated", "Each extra bathroom",
         "Private room (vs. entire home)", "Shared bathroom (vs. private)",
         "Superhost (vs. not)", "Each additional review", "Rating, +1 star")

results <- tibble(
  Feature = lab,
  pct = (exp(coef(model_final)[key]) - 1) * 100,
  lo  = (exp(ci[key, 1]) - 1) * 100,
  hi  = (exp(ci[key, 2]) - 1) * 100,
  p   = coeftest(model_final, vcov = vc)[key, 4]
)
print(as.data.frame(results), digits = 3)

key_tab <- cbind(b = coef(model_final)[key],
                 robust_se = sqrt(diag(vc))[key],
                 pct = results$pct,
                 p = results$p)
print(round(key_tab, 4))

# Neighborhood significance
nb_terms <- grep("^neighborhood", names(coef(model_final)), value = TRUE)
nb_F <- linearHypothesis(model_final, nb_terms, vcov = vc, test = "F")
nb_F

# Model comparison
set.seed(5029)
train_id <- sample(nrow(airbnb), round(0.8 * nrow(airbnb)))
TData <- airbnb[train_id, ]
VData <- airbnb[-train_id, ]

rmse_holdout <- function(m_formula) {
  m <- lm(m_formula, data = TData)
  pred <- exp(predict(m, VData) + sigma(m)^2 / 2)
  sqrt(mean((VData$price - pred)^2))
}
RMSE_size <- rmse_holdout(formula(model_size))
RMSE1 <- rmse_holdout(formula(model))
RMSE2 <- rmse_holdout(formula(model2))
RMSE3 <- rmse_holdout(formula(model3))

comp <- data.frame(
  Model = c("Size only", "Model 1", "Model 2", "Model 3"),
  adjR2 = sapply(list(model_size, model, model2, model3), function(m) summary(m)$adj.r.squared),
  AIC   = AIC(model_size, model, model2, model3)$AIC,
  BIC   = BIC(model_size, model, model2, model3)$BIC,
  RMSE  = c(RMSE_size, RMSE1, RMSE2, RMSE3)
)
print(comp, digits = 3)

# Partial F tests
anova(model3, model)
anova(model, model2)

# Diagnostics
vif(model_final)
bptest(model_final)

# Forest plot
fp <- tibble(
  label = c("Each extra bedroom", "Each extra guest", "Each extra bathroom",
            "Private room (vs. entire)", "Shared bath (vs. private)",
            "Superhost (vs. not)", "Each additional review", "Star rating (+1 star)"),
  pct = results$pct, lo = results$lo, hi = results$hi,
  b = key_tab[, "b"], se = key_tab[, "robust_se"], p = results$p,
  y = 9:2
) %>% mutate(dir = ifelse(pct > 0, "up", "down"),
             pct_lab = paste0(ifelse(pct > 0, "+", "−"), floor(abs(pct) + 0.5), "%"),
             b_lab = ifelse(b < 0, paste0("−", sprintf("%.3f", abs(b))), sprintf("%.3f", b)),
             se_lab = sprintf("%.3f", se),
             p_lab = ifelse(p < 0.001, "<0.001", sprintf("%.3f", p)))
xc <- c(pct = 76, b = 106, se = 142, p = 184)
fp <- fp %>%
  filter(!label %in% c("Each extra bathroom",
                       "Each additional review"))
p4_forest <- ggplot(fp, aes(y = y)) +
  annotate("segment", x = 0, xend = 0, y = 0.7, yend = 9.5, linetype = "dashed", color = ink) +
  geom_errorbarh(aes(xmin = lo, xmax = hi), height = 0, linewidth = 0.7, color = ink) +
  geom_point(aes(x = pct, color = dir), size = 2.2) +
  geom_text(aes(x = -150, label = label), hjust = 0, size = 3.1, color = ink) +
  geom_text(aes(x = xc["pct"], label = pct_lab, color = dir), fontface = "bold", size = 3.1) +
  geom_text(aes(x = xc["b"], label = b_lab), size = 3.1, color = ink) +
  geom_text(aes(x = xc["se"], label = se_lab), size = 3.1, color = ink) +
  geom_text(aes(x = xc["p"], label = p_lab), size = 3.1, color = ink) +
  annotate("text", x = -150, y = 1, label = paste0("Neighborhood (", length(nb_terms), " terms)"), hjust = 0, size = 3.1, color = ink) +
  annotate("text", x = mean(xc[c("b", "se")]), y = 1,
           label = paste0("joint F = ", round(nb_F$F[2], 1)), size = 3.1, color = ink) +
  annotate("text", x = xc["p"], y = 1, label = ifelse(nb_F$`Pr(>F)`[2] < 0.001, "<0.001", sprintf("%.3f", nb_F$`Pr(>F)`[2])), size = 3.1, color = ink) +
  annotate("text", x = c(-150, 0, xc), y = 10, hjust = c(0, rep(0.5, 5)), size = 3.1, fontface = "bold", color = ink,
           label = c("Feature", "Change in price", "% change", "b", "Robust SE", "p-value")) +
  geom_hline(yintercept = c(9.5, 1.5), color = "#D6D1C7", linewidth = 0.4) +
  scale_color_manual(values = c(up = teal, down = coral), guide = "none") +
  scale_x_continuous(limits = c(-150, 205), breaks = c(-30, 0, 30),
                     labels = c("−30%", "0", "+30%")) +
  scale_y_continuous(limits = c(0.4, 10.4)) +
  labs(x = NULL, y = NULL) +
  theme_minimal(base_size = 9) +
  theme(panel.grid = element_blank(), axis.text.y = element_blank(), axis.text.x = element_text(color = "#4A4F57"))
print(p4_forest)
ggsave("slide4_forest.png", p4_forest, width = 5.6, height = 3.6, dpi = 300, bg = "white")


# SLIDE 5: BUSINESS TAKEAWAYS (PREDICTIONS)

# Prediction scenarios
scenarios <- tibble(
  Listing      = c("Private room, 2 guests, Mission", "2BR entire home, 4 guests, Mission",
                   "2BR entire home, 4 guests, Marina", "3BR entire home, 6 guests, Noe Valley"),
  bedrooms     = c(1, 2, 2, 3),
  accommodates = c(2, 4, 4, 6),
  bathrooms = median(airbnb$bathrooms),
  number_of_reviews = median(airbnb$number_of_reviews),
  room_type    = c("Private room", "Entire home/apt", "Entire home/apt", "Entire home/apt"),
  shared_bath  = factor("Not shared", levels = levels(airbnb$shared_bath)),
  superhost    = factor("No", levels = levels(airbnb$superhost)),
  review_scores_rating = median(airbnb$review_scores_rating),
  neighborhood = c("Mission", "Mission", "Marina", "Noe Valley")
)
pred_int <- exp(predict(model_final, newdata = scenarios, interval = "prediction", level = 0.95))
cbind(scenarios["Listing"], round(pred_int))

# Dollar examples
round(pred_int[2, "fit"] * results$pct[1] / 100)
round(pred_int[2, "fit"] * results$pct[2] / 100)
round(pred_int[1, "fit"] * abs(results$pct[5]) / 100)
round(pred_int[2, "fit"] * results$pct[6] / 100)
round(pred_int[3, "fit"] - pred_int[2, "fit"])
round(100 * (pred_int[3, "fit"] / pred_int[2, "fit"] - 1))

# Like-for-like prices
like <- function(bed, guests, room, nb, host = "No") {
  d <- scenarios[2, ]
  d$bedrooms <- bed
  d$accommodates <- guests
  d$room_type <- room
  d$neighborhood <- nb
  d$superhost <- factor(host, levels = levels(airbnb$superhost))
  round(exp(predict(model_final, newdata = d)))
}
like(1, 2, "Entire home/apt", "Mission")
like(2, 4, "Entire home/apt", "Mission")
like(2, 4, "Entire home/apt", "North Beach")
like(2, 4, "Entire home/apt", "Bayview")
like(2, 4, "Entire home/apt", "Mission", host = "Yes")
like(1, 2, "Private room", "Mission")

