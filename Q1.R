library(gapminder)
library(ggplot2)
library(dplyr)
library(GGally)
library(mclust)
library(ggrepel)
library(dbscan)

#hist(df$gdpPercap, breaks = 50, main = "GDP per capita", xlab = "GDP per capita")
#hist(log(df$gdpPercap), breaks = 50, main = "Log GDP per capita", xlab = "log(GDP per capita)")

# 1.A
df <- gapminder::gapminder %>% filter(year %in% c(1952, 2007))
X <- df %>% select(lifeExp, gdpPercap, pop)

X_tran <- df %>%
  mutate(
    logGDP = log(gdpPercap),
    logPop = log(pop),
  ) %>%
  select(lifeExp, logGDP, logPop) %>%
  mutate(across(everything(), scale))

ggplot(X_tran, aes(x = logGDP, y = logPop)) +
  geom_point(alpha = 0.7) +
  labs(x = "Life Expectancy", y = "Population") +
  theme_minimal()

ggplot(X_tran, aes(x = lifeExp, y = logPop)) +
  geom_point(alpha = 0.7) +
  labs(x = "Life Expectancy", y = "Population") +
  theme_minimal()

ggplot(X_tran, aes(x = lifeExp, y = logGDP)) +
  geom_point(alpha = 0.7) +
  labs(x = "Life Expectancy", y = "Population") +
  theme_minimal()

# Drop population
X <- X[, c("logGDP", "lifeExp")]
X_tran <- X[, c("gdpPercap", "lifeExp")]

# 1.2
db_mod <- dbscan(X, eps = 0.1)
gmm_vvv_mod <- Mclust(X, modelNames = "VVV")
gmm_vve_mod <- Mclust(X, modelNames = "VVE")
gmm_vvv_mod_tran <- Mclust(X_tran, modelNames="VVV")

summary(gmm_vvv_mod)
summary(gmm_vvv_mod_tran)

# Plot clusters
plot(X, col = db_mod$cluster)
plot(gmm_vvv, what = "classification", xlim=range(X$lifeExp), ylim=range(X$logGDP))
plot(gmm_vve, what = "classification")

X_results <- X_tran
X_results$gmm_vvv_cluster <- gmm_vvv_mod$classification
X_results$gmm_vve_cluster <- gmm_vve_mod$classification
X_results$dbscan_cluster <- db_mod$cluster

ggplot(X_results, aes(x = lifeExp, y = logGDP,  colour = factor(gmm_vvv_cluster))) +
  geom_point(alpha = 0.7) +
  labs(x = "Life Expectancy", y = "Log GDP") +
  theme_minimal()

ggplot(X_results, aes(x = lifeExp, y = logGDP,  colour = factor(gmm_vve_cluster))) +
  geom_point(alpha = 0.7) +
  labs(x = "Life Expectancy", y = "Log GDP") +
  theme_minimal()

ggplot(X_results, aes(x = lifeExp, y = logGDP,  colour = factor(dbscan_cluster))) +
  geom_point(alpha = 0.7) +
  labs(x = "Life Expectancy", y = "Log GDP") +
  theme_minimal()

plot()



ggplot(X, aes(x = lifeExp, y = logPop)) +
  geom_point(alpha = 0.7) +
  labs(x = "Life Expectancy", y = "Population") +
  theme_minimal()

ggplot(X, aes(x = lifeExp, y = logGDP)) +
  geom_point(alpha = 0.7) +
  labs(x = "Life Expectancy", y = "Population") +
  theme_minimal()



plot(gmm_vvv, what = "BIC")
plot(gmm_vve, what = "BIC")

gmm <- Mclust(df[, c("lifeExp", "gdpPercap")])


gmm$classification

df$cluster

df$cluster <- gmm$classification
df
smallest_cluster <- df %>%
  count(cluster) %>%
  arrange(n) %>%
  slice(1) %>%
  pull(cluster)

smallest_cluster

 summary(gmm)
gmm_fit
summary(gmm_fit)
plot(gmm_fit, what = "BIC")

# 1.C.

hist(df$gdpPercap, breaks = 30, main = "GDP per capita", xlab = "GDP per capita")
hist(log(df$gdpPercap), breaks = 30, main = "GDP per capita", xlab = "GDP per capita")

hist(df$lifeExp, breaks = 30, main = "GDP per capita", xlab = "GDP per capita")

 