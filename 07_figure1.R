# Figure 1: conceptual model (no data required).
source("00_setup.R")
box <- data.frame(
  x = c(1.4, 1.4, 1.4, 5.6, 3.5, 3.5),
  y = c(4.2, 3.0, 1.8, 3.0, 5.35, 0.45),
  lab = c("AI threat perception\n(RQ1)", "Human uniqueness belief\n(H1: +)", "Perceived educational\ncredential barriers (H2: −)",
          "Time to first employment\n(Waves 5–7)", "Left higher education\n(time-varying, Waves 5–7)",
          "Covariates (Wave 4): gender, year of entry, leave status, school type,\nfield of study, GPA, parental education, region, internship, general self-efficacy (proxy)"),
  w = c(2.3, 2.3, 2.3, 2.3, 2.6, 6.2), h = c(.8, .8, .8, .9, .7, .7),
  fill = c("#DCE6F1", "#DCE6F1", "#F2DCDB", "#FFFFFF", "#EEEEEE", "#EEEEEE"))
ar <- function(x, y, xe, ye, lt = "solid") annotate("segment", x = x, y = y, xend = xe, yend = ye, linetype = lt,
  arrow = arrow(length = unit(.18, "cm"), type = "closed"), linewidth = .5)
dash <- function(x, y, xe, ye) { k <- .12 / sqrt((xe - x)^2 + (ye - y)^2)   # dashed shaft with a solid arrowhead
  list(annotate("segment", x = x, y = y, xend = xe - k * (xe - x), yend = ye - k * (ye - y), linetype = "dashed", linewidth = .5),
       ar(xe - k * (xe - x), ye - k * (ye - y), xe, ye)) }
p <- ggplot() +
  geom_rect(data = box, aes(xmin = x - w/2, xmax = x + w/2, ymin = y - h/2, ymax = y + h/2, fill = I(fill)), color = "grey25", linewidth = .4) +
  geom_text(data = box, aes(x, y, label = lab), size = 3.6, lineheight = .95) +
  ar(2.55, 4.2, 4.45, 3.15) + ar(2.55, 3.0, 4.45, 3.0) + ar(2.55, 1.8, 4.45, 2.85) +
  dash(2.4, 2.2, 2.95, 2.99) + dash(2.55, 2.02, 3.9, 3.45) +
  dash(2.55, 3.3, 3.12, 3.89) +
  annotate("text", x = 1.25, y = 2.4, label = "exploratory moderation (dashed)", size = 2.9, fontface = "italic", hjust = .5) +
  ar(3.5, 5.0, 5.0, 3.45) + ar(3.5, 0.8, 5.0, 2.55) +
  coord_cartesian(xlim = c(0.2, 6.8), ylim = c(0.04, 5.76), expand = FALSE) + theme_void()
ggsave("output/figure1_conceptual_model.png", p, width = 7.5, height = 3.254, dpi = 300, bg = "white")
