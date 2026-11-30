# Step 9. The conceptual diagram of the paper (framework figure of the chapter on the framework and hypotheses): the pathway of a patient with COPD
# in JKN, what the claims record at each step and what lies outside the claims. The diagram is drawn from the text below and uses no data.
# Reads R/04_prepare.R (ARC_INK); writes outputs/tables/framework_fig1.csv.

f_framework <- function() {
  wrap <- function(x, w = 17) vapply(x, function(s) paste(strwrap(s, w), collapse = "\n"), "")
  step <- c("Community: exposure to smoke, cough, breathlessness, decision to seek care", "Primary care (FKTP): diagnosis by symptoms, treatment, referral",
            "Hospital outpatient care (FKRTL): specialist care, lung function test", "Hospital admission: worsening of the disease, stay, discharge or death",
            "Spending by JKN on hospital claims")
  seen <- c("Membership segment, age, sex, province of residence", "Primary care claims with a diagnosis J40 to J44",
            "Outpatient claims with the diagnosis, the package, the amount and the referral link", "Admissions with the diagnosis, the length of stay, the status at discharge and the amount",
            "Verified amount of hospital claims")
  hyp  <- c("H8", "H1, H2", "H2, H5", "H3, H4", "H6, H7")
  xmin <- 1 + (0:4) * 19.8; w <- 17.8
  top  <- data.frame(x0 = xmin, x1 = xmin + w, y0 = 46, y1 = 66, lab = wrap(step), tag = hyp)
  mid  <- data.frame(x0 = xmin, x1 = xmin + w, y0 = 21, y1 = 39, lab = wrap(seen))
  out  <- data.frame(x0 = 1, x1 = 99, y0 = 0.8, y1 = 15,
    lab = "Outside claims: smoking and other exposure of each patient, COPD that is never diagnosed, the result of a lung function test, the stage of the disease, care in private practice and care paid out of pocket, treatment and follow-up after discharge, and the cause of death")
  d <- rbind(data.frame(row = "pathway", label = step), data.frame(row = "recorded in claims", label = seen), data.frame(row = "outside claims", label = out$lab))
  utils::write.csv(d, file.path("outputs", "tables", "framework_fig1.csv"), row.names = FALSE)
  sz <- 3.5
  ggplot2::ggplot() +
    ggplot2::geom_rect(data = top, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5) +
    ggplot2::geom_text(data = top, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = lab), size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::geom_text(data = top, ggplot2::aes(x = (x0 + x1) / 2, y = 69.5, label = tag), size = sz, fontface = "bold", colour = ARC_INK) +
    ggplot2::geom_segment(data = top[-5, ], ggplot2::aes(x = x1, xend = x1 + 2, y = 56, yend = 56), colour = "black", linewidth = 0.5,
                          arrow = grid::arrow(length = grid::unit(2.2, "mm"), type = "closed")) +
    ggplot2::geom_segment(data = top, ggplot2::aes(x = (x0 + x1) / 2, xend = (x0 + x1) / 2, y = y0, yend = 39), colour = "black", linewidth = 0.4, linetype = "22") +
    ggplot2::geom_rect(data = mid, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5) +
    ggplot2::geom_text(data = mid, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = lab), size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::geom_rect(data = out, ggplot2::aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1), fill = "white", colour = "black", linewidth = 0.5, linetype = "22") +
    ggplot2::geom_text(data = out, ggplot2::aes(x = (x0 + x1) / 2, y = (y0 + y1) / 2, label = vapply(lab, function(s) paste(strwrap(s, 105), collapse = "\n"), "")),
                       size = sz, lineheight = 0.95, colour = "black") +
    ggplot2::scale_x_continuous(limits = c(0, 100), expand = c(0, 0)) + ggplot2::scale_y_continuous(limits = c(0, 72), expand = c(0, 0)) +
    ggplot2::theme_void() + ggplot2::theme(plot.background = ggplot2::element_rect(fill = "white", colour = NA), plot.margin = ggplot2::margin(4, 4, 4, 4))
}
