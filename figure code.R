#########violet plot
tmp1 <- melt(dt1,
             id.vars = c("ID"),
             measure.vars = c(pta_variables_left, pta_variables_right),
             value.name = "audiometer")
tmp1[, v := tstrsplit(variable, "_", keep = 3)]
tmp1$v<-paste0(tmp1$v,"Hz")

tmp1$side <- fifelse(tmp1$variable %in% pta_variables_left, "Left", "Right")
tmp1$variable <- NULL

tmp2 <- melt(dt1,
             id.vars = c("ID"),
             measure.vars = c(tx_variables_left, paste0("predleft_", 1:4),
                              tx_variables_right, paste0("predright_", 1:4)))
tmp2$group <- fifelse(grepl("pred", tmp2$variable), "Adjusted", "Unadjusted")
tmp2[, last_num := as.integer(sub(".*_(\\d+)$", "\\1", variable))]
tmp2$v<-ifelse(tmp2$last_num==1,"500",ifelse(
  tmp2$last_num==2,"1000",ifelse(
    tmp2$last_num==3,"2000",ifelse(
      tmp2$last_num==4,"4000",tmp2$last_num
    ))))
tmp2$v<-paste0(tmp2$v,"Hz")
tmp2$side <- fifelse(tmp2$variable %in% c(tx_variables_left, paste0("predleft_", 1:4)),
                     "Left", "Right")
tmp2$variable <- NULL
tmp2$last_num <- NULL
dfm <- merge(tmp1,
             tmp2,
             by = c("ID", "v", "side"),
             all = TRUE)

dfm$v <- factor(dfm$v,
                levels = c("500Hz", "1000Hz", "2000Hz", "4000Hz"),
                ordered = TRUE)
dfm$group <- factor(dfm$group,
                    levels = c("Unadjusted", "Adjusted"),
                    ordered = TRUE)
dfm$diff <- dfm$value - dfm$audiometer
p2 <- ggplot(dfm, aes(x = v, y = diff, fill = group))+
  geom_violin(alpha = .6, trim = FALSE)+
  geom_boxplot(width = .2,
               alpha = .6,
               fatten = NULL,
               position = position_dodge(.9))+
  stat_summary(fun = "mean", geom = "point",
               position = position_dodge(.9)) +
  stat_summary(fun.data = "mean_se", geom = "errorbar", width = .1,
               position = position_dodge(.9))+
  scale_fill_brewer(palette="Set1") +
  facet_wrap(~side, labeller = labeller(side = ~ paste(.x, "ear"))) +
  labs(x = "Frequency (Hz)",
       y = "Difference between audiometer",
       fill = "",
       title = "Android Ipad-based test") +
  geom_hline(yintercept = 0, linetype = 2, col = "black") +
  geom_hline(yintercept = -10, linetype = 2, col = "red") +
  geom_hline(yintercept = 10, linetype = 2, col = "red") +
  theme_classic()+
  theme(legend.position = "top")

dfm$in5 <- abs(dfm$diff) <= 5
dfm$in10 <- abs(dfm$diff) <= 10

d <- melt(dfm, id.vars = c("v", "group", "side"),
          measure.vars = c("in5", "in10"))
d <- d[,.(txt = sprintf("%i (%.1f)", sum(value), 100*mean(value))),
       by = c("side", "v", "group", "variable")]

# d$variable <- factor()

p1 <- mk_tab(d[variable == "in5", ], title = "Within 5 dB")
p2 <- mk_tab(d[variable == "in10", ], title = "Within 10 dB")

g <- rbind(ggplotGrob(p1), ggplotGrob(p2))
x <- arrangeGrob(p, g,
                 ncol = 1,
                 heights = c(7, 2.5))

############forest plot
library(epiR)
tabs1 <- prep_tables(dt1)

c0 <- teststat_fn(table(dt1$pta.c0.tx, dt1$pta.c0))
setnames(tabs1$c0, "estimate", "estimate.1")

x.c0 <- merge(c0[,c(1:2)], tabs1$c0[,c(1:2)], all= TRUE, sort = FALSE)
var_lab(x.c0$estimate) <- "未校正"
var_lab(x.c0$estimate.1) <- "分别矫正双耳PTA"

c1 <- teststat_fn(table(dt1$pta.c1.tx, dt1$pta.c1))
setnames(tabs1$c1, "estimate", "estimate.1")

x.c1 <- merge(c1[,c(1:2)], tabs1$c1[,c(1:2)], all= TRUE, sort = FALSE)
var_lab(x.c1$estimate) <- "未校正"
var_lab(x.c1$estimate.1) <- "分别矫正双耳PTA"

# Testing performed by different individuals
names(dt1)
tab_conf <- table(to_factor(dt1$pta.c0.txpred),
                  to_factor(dt1$pta.c0))

round(100*prop.table(tab_conf, 3), 1)

# Wihtout adjusting for noise
dfm <- dt1
c0 <- teststat_fn(table(dfm$pta.c0.tx, dfm$pta.c0))
c1 <- teststat_fn(table(dfm$pta.c1.tx, dfm$pta.c1))
r0<-list(c0 = c0, c1 = c1)

x.c0 <- list(r0$c0)
x.c0 <- lapply(1:length(x.c0), function(i){
  out <- x.c0[[i]][,1:2]
  colnames(out)[2] <- paste0("estimate", i)
  var_lab(out[[2]]) <- names(x.c0)[i]
  return(out)
})

x.c0 <- Reduce(function(x, y) merge(x, y,
                                    all = TRUE, sort = FALSE),
               x.c0)

x.c1 <- list(r0$c1)
x.c1 <- lapply(1:length(x.c1), function(i){
  out <- x.c1[[i]][,1:2]
  colnames(out)[2] <- paste0("estimate", i)
  var_lab(out[[2]]) <- names(x.c1)[i]
  return(out)
})

x.c1 <- Reduce(function(x, y) merge(x, y,
                                    all= TRUE, sort = FALSE), x.c1)
r <- prep_tables(dt1)
tab0 <- r[["tab0"]]
tab0 <- as.data.table(tab0)

out1 <- rbindlist(r0, idcol = "measure")
out1$type <- "Unadjusted"

out2 <- rbindlist(list(c0 = r$c0, c1 = r$c1), idcol = "measure", use.names = TRUE, fill = TRUE)
out2$type <- "Adjusted"
out <- rbind(out1, out2)
out$measure <- fcase(
  out$measure == "c0", "20 dB cutoff",
  out$measure == "c1", "35 dB cutoff"
)
out$type <- factor(out$type,
                   levels = c("Unadjusted", "Adjusted"),
                   ordered = TRUE)
fig_dt1 <- out[is.na(statistic), ]
fig_dt1$label <- ifelse(grepl("true \\+", fig_dt1$label), "se", "sp")

fig_dt1 <- fig_dt1[order(type, measure, label), ]
fig_dt1 <- fig_dt1[,.(tot=paste(estimate, collapse = "\n")),
                   by = c("type", "label", "measure")]
fig_dt1 <- dcast(fig_dt1, type + measure ~ label,
                 value.var = "tot")
fig_dt2 <- out[statistic %in% c("se", "sp"),
               c("type", "measure", "label",
                 "est", "lower", "upper")]

fig_dt2 <- dcast(fig_dt2, type + measure ~  label,
                 value.var = c("est", "lower", "upper"))

fig_dt2 <- merge(fig_dt2, fig_dt1,
                 by = c("type", "measure"),
                 sort = FALSE)
fig_dt2$type <- as.character(fig_dt2$type)
fig_dt2 <- grouped_data(fig_dt2, "type")
fig_dt2$se.ci <- paste(rep(" ", 20), collapse = " ")
fig_dt2$sp.ci <- paste(rep(" ", 20), collapse = " ")
write.csv(fig_dt2,file = "output1121/iphone forest plot data.csv")
fig_dt <- fig_dt2[,c("measure", "se", "se.ci", "sp", "sp.ci")]
fig_dt[is.na(fig_dt)] <- ""
library(forestploter)
tm <- forest_theme(base_size = 10,
                   footnote_gp = gpar(col = "blue"))
names(fig_dt2)
p <- forest(fig_dt,
            est = list(fig_dt2$est_Sensitivity,
                       fig_dt2$est_Specificity),
            lower = list(fig_dt2$lower_Sensitivity,
                         fig_dt2$lower_Specificity),
            upper = list(fig_dt2$upper_Sensitivity,
                         fig_dt2$upper_Specificity),
            ci_column = c(3, 5),
            xlim = list(c(0.8, 1),c(0.3, 1)),
            nudge_y = 0.3,
            ticks_at = list(c(0.8,0.9, 1),c(0.4, 0.6, 0.8, 1)),
            theme = tm)
g <- edit_plot(p,
               part = "header",
               which = "text",
               label = "")

g <- add_text(g,
              text = "Sensitivity (95% CI)",
              part = "header",
              col = 2:3,
              gp = gpar(fontface = "bold"))

g <- add_text(g,
              text = "Specificity (95% CI)",
              part = "header",
              col = 4:5,
              gp = gpar(fontface = "bold"))

g <- edit_plot(g,
               row = which(fig_dt$measure %in% c("Unadjusted", "Adjusted")),
               gp = gpar(fontface = "bold"))