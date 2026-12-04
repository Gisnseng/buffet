# Charts and one-line findings for the dashboard in lab6_6.r.
# lab6_6.r sources this after building restaurants, train_data and test_data.
# Styles are in www/dashboard.css.

library(ggplot2)

accent <- "#c2410c"
ink <- "#1c1917"
muted <- "#5f5953"
neutral <- "#b9b2a9"

# Fit once on first use, then reuse
memo <- function(f) { v <- NULL; function() { if (is.null(v)) v <<- f(); v } }
fit_stars <- memo(function() lm(stars ~ buffet + cuisine + city_group + price_tier + log_reviews, data = train_data))
fit_open <- memo(function() glm(is_open ~ buffet + cuisine + city_group + price_tier + stars + log_reviews, data = train_data, family = binomial))

# Same sample and clustering as the Cluster tab's printed summary (it sets the same seed first)
cluster_mix <- memo(function() {
  set.seed(438)
  buffets <- restaurants[restaurants$buffet == "Flagged", ]
  not_buffet <- restaurants[restaurants$buffet == "No flag", ]
  mix <- rbind(buffets[sample(nrow(buffets), 100), ], not_buffet[sample(nrow(not_buffet), 100), ])
  features <- mix[c("log_reviews", "price_tier")]
  features$log_reviews[is.na(features$log_reviews)] <- 0
  features$price_tier <- as.character(features$price_tier)
  features$price_tier[features$price_tier == "Unknown"] <- "0"
  features$isBuffet <- as.numeric(mix$buffet == "Flagged")
  mix$cluster <- paste("Cluster", kmeans(features, 2, iter.max = 10)$cluster)
  mix
})

# layout pieces
brand_mark <- HTML('<svg width="28" height="28" viewBox="0 0 28 28" aria-label="Buffet or not"><circle cx="14" cy="14" r="11.5" fill="none" stroke="#c2410c" stroke-width="2.5"/><circle cx="14" cy="14" r="5.5" fill="#c2410c"/></svg>')
page_head <- function(title, finding) div(class = "page-head", h2(title), p(HTML(finding)))
chart_card <- function(title, meta, ...) div(class = "panel", div(class = "panel-head", h3(title), span(class = "meta", meta)), ...)
chart_pair <- function(...) div(class = "pair", ...)

# chart style
theme_dash <- function() {
  theme_minimal(base_size = 13) +
    theme(text = element_text(colour = ink), axis.text = element_text(colour = muted, size = 11),
          axis.title = element_text(colour = muted, size = 11), axis.ticks = element_blank(),
          panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
          panel.grid.major.y = element_line(colour = "#ebe6e0"),
          legend.position = "top", legend.justification = "left", legend.title = element_blank(),
          legend.text = element_text(colour = muted, size = 10), legend.key.size = unit(10, "pt"),
          legend.key.spacing.x = unit(10, "pt"), legend.margin = margin(0, 0, 6, 0),
          plot.background = element_rect(fill = NA, colour = NA), panel.background = element_rect(fill = NA, colour = NA))
}

# Two groups side by side, buffet in the brand colour. `d` has columns x, group, n.
group_bars <- function(d, ylab = NULL) {
  ggplot(d, aes(x, n, fill = group)) +
    geom_col(position = position_dodge(width = 0.78), width = 0.7) +
    scale_fill_manual(values = c(Buffet = accent, Regular = neutral, "Cluster 1" = "#44403c", "Cluster 2" = neutral)) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.08))) +
    labs(x = NULL, y = ylab) + theme_dash()
}
tiers <- function(x) factor(x, levels = c("1", "2", "3", "4", "Unknown"), labels = c("$", "$$", "$$$", "$$$$", "Unknown"))
shares <- function(x, g) {  # share of each group at each value of x
  d <- as.data.frame(prop.table(table(x, g), margin = 2))
  names(d) <- c("x", "group", "n")
  d$group <- ifelse(d$group == "Flagged", "Buffet", "Regular")
  d
}

# Dot and whisker chart of a model's summary table, buffet highlighted
coef_table <- function(fit, exponentiate = FALSE) {
  cf <- summary(fit)$coefficients
  ci <- confint.default(fit)
  d <- data.frame(term = rownames(cf), est = cf[, 1], p = cf[, ncol(cf)], lo = ci[, 1], hi = ci[, 2])[-1, ]
  if (exponentiate) d[c("est", "lo", "hi")] <- exp(d[c("est", "lo", "hi")])
  d$label <- sub("buffetFlagged", "Buffet", sub("price_tier", "Price ", sub("cuisine", "Cuisine: ", sub("city_group", "City: ", d$term))))
  d$label <- sub("log_reviews", "Reviews (log scale)", d$label)
  d <- d[order(d$est), ]
  d$label <- factor(d$label, levels = d$label)
  d$kind <- factor(ifelse(d$term == "buffetFlagged", "Buffet", ifelse(d$p < 0.05, "p < 0.05", "p ≥ 0.05")),
                   levels = c("Buffet", "p < 0.05", "p ≥ 0.05"))
  d
}
# coefficient plot for model summaries
coef_plot <- function(d, ref, xlab, log_scale = FALSE) {
  p <- ggplot(d, aes(y = label, colour = kind)) +
    geom_vline(xintercept = ref, colour = "#c9c2b9", linetype = "dashed") +
    geom_segment(aes(x = lo, xend = hi, yend = label), linewidth = 0.9) +
    geom_point(aes(x = est), size = 2.8) +
    scale_colour_manual(values = c(Buffet = accent, "p < 0.05" = "#44403c", "p ≥ 0.05" = neutral), drop = FALSE) +
    labs(x = xlab, y = NULL) + theme_dash() +
    theme(panel.grid.major.x = element_line(colour = "#ebe6e0"), panel.grid.major.y = element_blank(), axis.text.y = element_text(colour = ink))
  if (log_scale) p + scale_x_log10(breaks = c(0.25, 0.5, 1, 2, 4), labels = c("0.25", "0.5", "1", "2", "4")) else p
}
buffet_row <- function(d) d[d$term == "buffetFlagged", ]

# one finding and one or two charts per tab
summary_head <- function() {
  m <- tapply(restaurants$stars, restaurants$buffet, mean, na.rm = TRUE)
  page_head("Summary", sprintf("Buffets average <b>%.2f stars</b> against %.2f for regular restaurants, across %s restaurants.",
                               m[["Flagged"]], m[["No flag"]], format(nrow(restaurants), big.mark = ",")))
}
# summary tab: price distribution by buffet flag
summary_price_plot <- function() {
  d <- shares(tiers(restaurants$price_tier), restaurants$buffet)
  group_bars(d) + scale_y_continuous(labels = function(v) paste0(100 * v, "%"), expand = expansion(mult = c(0, 0.08)))
}

# stars tab: buffet effect on ratings
stars_head <- function() {
  b <- buffet_row(coef_table(fit_stars()))
  page_head("Stars", sprintf("With cuisine, city, price and review count held equal, buffets are rated <b>%.2f stars</b> %s regular restaurants.",
                             abs(b$est), ifelse(b$est < 0, "below", "above")))
}
stars_plot <- function() coef_plot(coef_table(fit_stars()), 0, "Change in predicted stars")

# open tab: buffet effect on being open
open_head <- function() {
  b <- buffet_row(coef_table(fit_open(), exponentiate = TRUE))
  page_head("Open", sprintf("Holding stars, price, cuisine and city equal, a buffet has <b>%.0f%% %s</b> odds of still being open than a regular restaurant.",
                            abs(100 * (b$est - 1)), ifelse(b$est < 1, "lower", "higher")))
}

open_plot <- function() coef_plot(coef_table(fit_open(), exponentiate = TRUE), 1, "Odds ratio of being open (log scale)", log_scale = TRUE)

# ratings tab: buffet effect on high ratings
ratings_head <- function() {
  top <- tapply(restaurants$stars >= 4, restaurants$buffet, mean, na.rm = TRUE)
  page_head("Ratings", sprintf("<b>%.0f%% of buffets</b> are rated 4 stars or more, against %.0f%% of regular restaurants.",
                               100 * top[["Flagged"]], 100 * top[["No flag"]]))
}
ratings_plot <- function() group_bars(shares(restaurants$stars, restaurants$buffet)) + labs(x = "Yelp rating (stars)") +
  scale_y_continuous(labels = function(v) paste0(100 * v, "%"), expand = expansion(mult = c(0, 0.08)))

# cluster tab: buffet distribution across clusters
cluster_head <- function() {
  cl <- cluster_mix()
  s <- tapply(cl$buffet == "Flagged", cl$cluster, mean)
  page_head("Cluster", sprintf("K-means %s: <b>%.0f%% of Cluster 1</b> are buffets, against %.0f%% of Cluster 2.",
                               ifelse(abs(s[[1]] - s[[2]]) < 0.25, "did not separate buffets from regular restaurants", "pulled buffets into one group"),
                               100 * s[[1]], 100 * s[[2]]))
}
cluster_mix_plot <- function() {
  cl <- cluster_mix()
  d <- as.data.frame(table(cl$cluster, cl$buffet))
  names(d) <- c("x", "group", "n")
  d$group <- ifelse(d$group == "Flagged", "Buffet", "Regular")
  group_bars(d, "Restaurants")
}
cluster_price_plot <- function() {
  cl <- cluster_mix()
  d <- as.data.frame(table(cl$price_tier, cl$cluster))
  names(d) <- c("x", "group", "n")
  d$x <- tiers(d$x)
  group_bars(d, "Restaurants")
}

# The cuisine comes from the text box on that tab
# shiny::validate, because jsonlite also defines validate()
cuisine_fit <- function(cuisine) {
  d <- droplevels(restaurants[restaurants$cuisine == cuisine, ])
  shiny::validate(need(nzchar(cuisine), "Enter a cuisine in the box on the left to see its chart."))
  shiny::validate(need(nrow(d) >= 10, sprintf("Not enough restaurants found for cuisine '%s'.", cuisine)),
           need(nrow(d) < 10 || (sum(d$buffet == "Flagged") >= 2 && nlevels(d$price_tier) > 1), "Too few buffets or price tiers to fit a model."))
  coef_table(lm(stars ~ buffet + price_tier + log_reviews, data = d))
}
cuisine_head <- function(cuisine) {
  b <- buffet_row(cuisine_fit(cuisine))
  page_head("Cuisine", sprintf("Among %s restaurants, buffets are rated <b>%.2f stars</b> %s regular ones after price and review count.",
                               cuisine, abs(b$est), ifelse(b$est < 0, "below", "above")))
}
cuisine_plot <- function(cuisine) coef_plot(cuisine_fit(cuisine), 0, "Change in predicted stars")
