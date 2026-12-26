library(ggplot2)
library(ggbeeswarm)

# The smaller group has a quarter as many observations, so its offsets halve.
d <- data.frame(group = rep(c("a", "b"), c(4, 16)), value = c(1:4, 1:16))
p <- ggplot(d, aes(group, value))
fixed <- layer_data(p + geom_quasirandom(varwidth = FALSE))
varied <- layer_data(p + geom_quasirandom(varwidth = TRUE))
x <- as.numeric(fixed$x)
centres <- round(x)
expected <- (x - centres) * ifelse(centres == 1, 0.5, 1)
stopifnot(isTRUE(all.equal(as.numeric(varied$x) - centres, expected)))

# Omitted observations must not change the scale of the remaining groups.
with_na <- rbind(d, data.frame(group = "b", value = NA_real_))
filtered <- layer_data(ggplot(with_na, aes(group, value)) +
                         geom_quasirandom(varwidth = TRUE, na.rm = TRUE))
stopifnot(isTRUE(all.equal(as.numeric(filtered$x), as.numeric(varied$x))))

# A zero dodge width puts separate groups at the same x position.
shared <- ggplot(d, aes(1, value, colour = group)) +
  geom_quasirandom(orientation = "x", width = 0.4, dodge.width = 0, varwidth = TRUE)
stopifnot(isTRUE(all.equal(as.numeric(layer_data(shared)$x) - 1, expected)))
