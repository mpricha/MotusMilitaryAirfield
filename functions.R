
#function to pull polygon by name

get_feature <- function(df, name) {
  df %>%
  filter(Name == name) %>%
  st_as_sfc(crs = 4326) %>% 
  st_zm(drop = TRUE, what = "ZM")
}

#Fisher's z-score

fisher_z <- function(r1,n1,r2,n2) {
  z1 <- atanh(r1)
  z2 <- atanh(r2)
  se1 <- 1 / sqrt(n1 - 3)
  se2 <- 1 / sqrt(n2 - 3)
  z_test <- (z1 - z2) / sqrt(se1^2 + se2^2)
  p <- 2 * (1 - pnorm(abs(z_test)))
  print(p)
}

#linear plateau model
#the relationship between x and y is a linear one 
#as long as x is less than the join point (i.e., threshold distance)

lp <- function(x, a, b, jp) {
  if_else(
    condition = x < jp,
    true = a + b * x,
    false = a + b * jp)
}
