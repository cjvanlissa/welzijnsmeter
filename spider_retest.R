library(MplusAutomation)
library(ggplot2)

m1 <- retest_wald$parameters$unstandardized
m1 <- m1[m1$paramHeader == "Means" & grepl("^(BELA|VRIJ|GEDA|EEN)", m1$param), ]
m1 <- m1[!grepl("^2", m1$LatentClass), ]
m1 <- m1[grepl("(1.1|2.2|3.3|4.4)$", m1$LatentClass), ]
m1$Class <- substr(m1$LatentClass, 5,5)
tmp <- m1[m1$param == "VRIJHEI1", c("est", "Class")]
m1$Class <- as.character(factor(m1$Class, levels = tmp$Class[order(tmp$est, decreasing = T)], labels = gsub(" .*$", "", classlabs)))

m1$Time <- substr(m1$param, 8,8)
m1$param <- substr(m1$param, 1,7)
m1$param <- c(BELASTI = "burden", VRIJHEI = "entrapment", GEDACHT = "worries", EENZAAM = "loneliness")[m1$param]



m2 <- table_results(mix4, columns = NULL)#mpluscont[[4]]$results$parameters$unstandardized
m2 <- m2[m2$Category == "Means", ]
m2$Class <- gsub(" .*$", "", classlabs)[m2$class]
m2$Time <- 3
#m2$param <- substr(m2$param, 1,7)

# m2$Class[m2$Class == 3] <- 44
# m2$Class[m2$Class == 4] <- 3

#m2$Class <- as.integer(substr(m2$Class, 1,1))
m1 <- m1[, c("param", "est", "Class", "Time")]
m2 <- m2[, c("lhs", "est", "Class", "Time")]
names(m2) <- names(m1)
df_plot <- rbind(m1, m2)
# ggplot(df_plot, aes(x = param, y = est, colour = Time)) +
#   geom_point() + facet_wrap(~Class)

# cat(paste0("[", m2$param, "1*", m2$est, "] (", "mc1", m2$Class, 1:4, ");"), sep = "\n")

library(ggplot2)

coord_radar <- function (theta = "x", start = 0, direction = 1) {
  theta <- match.arg(theta, c("x", "y"))
  r <- if (theta == "x") "y" else "x"
  ggproto("CordRadar", CoordPolar, theta = theta, r = r, start = start,
          direction = sign(direction),
          is_linear = function(coord) TRUE)
}

#
# ggplot(df_plot, aes(x = x, y = est, colour = LatentClass, group = LatentClass, linetype = LatentClass, shape = LatentClass)) +
#   geom_vline(xintercept = 1) +
#   geom_polygon(alpha = 0) +
#   geom_point() +
#   scale_y_continuous(limits = c(0, ymax)) +
#   scale_x_continuous(limits = c(-8, 8)) +
#   coord_radar() +
#   theme_minimal()
df_plot$est <- as.numeric(df_plot$est)
means <- df_plot
means$Variable <- ordered(means$param, levels = c("burden", "loneliness", "worries", "entrapment"), labels = c("burden", "loneliness", "worries", "entrapment"))
ymax = 4.5
means$x <- as.integer(means$Variable)
means$LatentClass <- means$Class
df_lab <- data.frame(
  x = means$x[match(levels(means$Variable), means$Variable)],
  y = 4.5,
  lab = levels(means$Variable),
  angle = c(270, 0, 90,0))

coord_radar <- function (theta = "x", start = 0, direction = 1) {
  theta <- match.arg(theta, c("x", "y"))
  r <- if (theta == "x") "y" else "x"
  ggproto("CordRadar", CoordPolar, theta = theta, r = r, start = start,
          direction = sign(direction),
          is_linear = function(coord) TRUE)
}
p_mean = ggplot(NULL) +
  geom_polygon(data = means, mapping = aes(x = x, y = est, colour = Time, group = Time, linetype = Time), alpha = 0) +
  geom_point(data = means, mapping = aes(x = x, y = est, colour = Time, group = Time, shape = Time)) +
  geom_text(mapping = aes(x = x, y = y, label = lab, angle = angle), data = df_lab) +
  scale_y_continuous(limits = c(0, ymax), expand = c(0,0)) +
  scale_x_continuous(limits = c(0, max(means$x)), expand = c(0,0)) +
  coord_radar() +
  theme_bw() +
  theme(axis.text.x = element_blank(),
        axis.title.x = element_blank(),
        #legend.position = c(0.1,.81),
        legend.title = element_blank())+
  labs(y = "Value", colour = "Class", shape = "Class", linetype = "Class")+
  facet_wrap(~Class) +
  scale_colour_discrete(labels=c('Study 2 T1', 'Study 2 T2', "Study 1"))+
  scale_shape_discrete(labels=c('Study 2 T1', 'Study 2 T2', "Study 1"))+
  scale_linetype_discrete(labels=c('Study 2 T1', 'Study 2 T2', "Study 1"))

ggsave("spider_retest.png", p_mean, device = "png", width = 120, height = 120, units = "mm")
