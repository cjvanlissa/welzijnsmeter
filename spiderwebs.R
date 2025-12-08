ymax = 4.2
library(tidySEM)
means <- table_results(mix4, columns = NULL)
means$est <- as.numeric(means$est)
#means <- mplusmix[[4]]$results$parameters$unstandardized
means <- means[which(means$Category == "Means"), ]
# means <- means[!grepl("#", means$param, fixed = T), ]
# means <- means[!grepl("#", means$param, fixed = T), ]
means$Variable <- ordered(means$lhs, levels = c("burden", "loneliness", "worries", "entrapment"), labels = c("Burden", "Loneliness", "Worries", "Entrapment"))
means$x <- (as.integer(means$Variable) * -2) +1


classlabs <- paste0(c("Entrapped", "Imbalanced", "Balanced", "Lonely"), " (", round(out$counts*100), "%)")
names(classlabs) <- paste0("class", 1:4)

means$class <- factor(classlabs[means$class])

library(ggplot2)

coord_radar <- function (theta = "x", start = 0, direction = 1) {
  theta <- match.arg(theta, c("x", "y"))
  r <- if (theta == "x") "y" else "x"
  ggproto("CordRadar", CoordPolar, theta = theta, r = r, start = start,
          direction = sign(direction),
          is_linear = function(coord) TRUE)
}



ymax = 4.5
means$x <- as.integer(means$Variable)
df_lab <- data.frame(
  x = means$x[match(levels(means$Variable), means$Variable)],
  y = 4.5,
  lab = levels(means$Variable),
  angle = c(270, 0, 90,0))

p_mean = ggplot(NULL) +
  geom_polygon(data = means, mapping = aes(x = x, y = est, colour = class, group = class, linetype = class), alpha = 0) +
  geom_point(data = means, mapping = aes(x = x, y = est, colour = class, group = class, shape = class)) +
  geom_text(mapping = aes(x = x, y = y, label = lab, angle = angle), data = df_lab) +
  scale_y_continuous(limits = c(0, ymax), expand = c(0,0)) +
  scale_x_continuous(limits = c(0, max(means$x)), expand = c(0,0)) +
  coord_radar() +
  theme_bw() +
  theme(axis.text.x = element_blank(),
        axis.title.x = element_blank(),
        legend.position.inside = c(0.1,.81),
        legend.title = element_blank())+
  labs(y = "Value", colour = "Class", shape = "Class", linetype = "Class")

ggsave("spiderwebs.png", p_mean, width = 21, height = 20, dpi = 300, units = "cm")
ggsave("spiderwebs.svg", p_mean, width = 21, height = 20, dpi = 300, units = "cm")

ymax = 1
props$x <- as.integer(props$Variable)
df_lab <- data.frame(
  x = props$x[match(levels(props$Variable), props$Variable)],
  y = ymax,
  lab = levels(props$Variable),
  angle = rep(0, 8))
    #seq(360, 0, length.out = 8))
props <- props[order(props$class, props$x), ]
p_prop = ggplot(NULL) +
  geom_polygon(data = props, mapping = aes(x = x, y = est, colour = class, group = class, linetype = class), alpha = 0) +
  geom_point(data = props, mapping = aes(x = x, y = est, colour = class, group = class, shape = class)) +
  geom_text(mapping = aes(x = x, y = y, label = lab, angle = angle), data = df_lab) +
  scale_y_continuous(limits = c(0, ymax), expand = c(0,0)) +
  scale_x_continuous(limits = c(.5, 8.5)) +
  coord_radar() +
  theme_bw() +
  theme(axis.text.x = element_blank(),
        axis.title.x = element_blank(),
        legend.position = "none") + #c(.92, .84))+
  labs(y = "Value", colour = "Class", shape = "Class", linetype = "Class")

require(gridExtra)
png("spiderwebs.png", width = 1000, height = 700, res = 100)
grid.arrange(p_mean, p_prop, ncol=2)
dev.off()


# Only continuous --------------------------------------------------------
mpluscont <- readRDS("mpluscont.RData")

means <- mpluscont[[4]]$results$parameters$unstandardized
means <- means[means$paramHeader == "Means", ]
means <- means[!grepl("#", means$param, fixed = T), ]
means <- means[!grepl("#", means$param, fixed = T), ]
means$Variable <- ordered(means$param, levels = c("BELASTING", "EENZAAMHEI", "GEDACHTEN", "VRIJHEID"), labels = c("Burden", "Loneliness", "Thoughts", "Freedom"))
means$x <- (as.integer(means$Variable) * -2) +1

means$x <- as.integer(means$Variable)
df_lab <- data.frame(
  x = means$x[match(levels(means$Variable), means$Variable)],
  y = 4.5,
  lab = levels(means$Variable),
  angle = c(270, 0, 90,0))

p_mean = ggplot(NULL) +
  geom_polygon(data = means, mapping = aes(x = x, y = est, colour = class, group = class, linetype = class), alpha = 0) +
  geom_point(data = means, mapping = aes(x = x, y = est, colour = class, group = class, shape = class)) +
  geom_text(mapping = aes(x = x, y = y, label = lab, angle = angle), data = df_lab) +
  scale_y_continuous(limits = c(0, ymax), expand = c(0,0)) +
  scale_x_continuous(limits = c(0, max(means$x)), expand = c(0,0)) +
  coord_radar() +
  theme_bw() +
  theme(axis.text.x = element_blank(),
        axis.title.x = element_blank(),
        legend.position = c(0.1,.81),
        legend.title = element_blank())+
  labs(y = "Value", colour = "Class", shape = "Class", linetype = "Class")


png("spiderwebs2.png", width = 700, height = 700, res = 100)
p_mean
dev.off()

