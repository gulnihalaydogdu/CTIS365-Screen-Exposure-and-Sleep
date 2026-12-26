# CTIS 365 - Term Project - Final (Phase III)
# Digital Screen Exposure and Sleep Quality among University Students
# Ozum Beril Kilic, Tunahan Akkus, Gulnihal Aydogdu

#put this script and the Excel file in the same folder, then
#Session > Set Working Directory > To Source File Location

cat("\014")
rm(list = ls())

#install any missing package (only the first time)
packages <- c("readxl", "plyr", "tidyr", "ggplot2")
missing <- packages[!(packages %in% rownames(installed.packages()))]
if (length(missing) > 0) install.packages(missing)

library(readxl)
library(plyr)
library(tidyr)
library(ggplot2)

#tested with ggplot2 3.3.6, 3.4.4 and 4.0.1
#if even a simple ggplot fails, update the packages: update.packages(ask = FALSE), then restart R
cat("R", R.version$major, ".", R.version$minor, " | ggplot2 ", as.character(packageVersion("ggplot2")), "\n", sep = "")

#in RStudio, use the folder of this script as the working directory
if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  try(setwd(dirname(rstudioapi::getSourceEditorContext()$path)), silent = TRUE)
}
if (!file.exists("Research M Project - Calon Crazy Rich (Responses).xlsx")) {
  stop("Excel file not found: put it in the same folder as this script and set the working directory there.")
}

dir.create("Final_outputs", showWarnings = FALSE)


#STEP 1: read the data
#source: Setiawan et al. (2026), Zenodo, doi: 10.5281/zenodo.21152421
raw <- read_excel("Research M Project - Calon Crazy Rich (Responses).xlsx")

str(raw)
nrow(raw)
ncol(raw)


#STEP 2: give the columns short names
#DSE = Digital Screen Exposure (9 items)
#SQ  = Sleep Quality (2 items)
#LF  = Learning Focus (4 items)
colnames(raw)

df <- data.frame(Age      = raw[[1]],
                 Program  = raw[[2]],
                 Semester = raw[[3]],
                 DSE1 = raw[[4]],    #long device use before bed
                 DSE2 = raw[[5]],    #device use close to bedtime
                 DSE3 = raw[[6]],    #device use makes falling asleep difficult
                 SQ1  = raw[[7]],    #wake up tired or unrefreshed
                 SQ2  = raw[[8]],    #less restful sleep after pre-bed device use
                 LF1  = raw[[9]],    #difficulty concentrating due to lack of sleep
                 LF2  = raw[[10]],   #sleepy or lose focus in class
                 DSE4 = raw[[11]],   #check social media or chats before bed
                 DSE5 = raw[[12]],   #use devices in bed
                 DSE6 = raw[[13]],   #screen light causes tired eyes before bed
                 DSE7 = raw[[14]],   #stay up late due to device use
                 DSE8 = raw[[15]],   #night device use affects sleep duration
                 LF3  = raw[[16]],   #reduced study productivity due to lack of sleep
                 LF4  = raw[[17]],   #difficulty understanding course material when sleep deprived
                 DSE9 = raw[[18]])   #pre-bed device use is a daily habit

head(df)

dse.items  <- c("DSE1", "DSE2", "DSE3", "DSE4", "DSE5", "DSE6", "DSE7", "DSE8", "DSE9")
sq.items   <- c("SQ1", "SQ2")
lf.items   <- c("LF1", "LF2", "LF3", "LF4")
all.items  <- c(dse.items, sq.items, lf.items)
main.items <- c(dse.items, sq.items)

#screen items whose wording already mentions sleep or tiredness (they overlap with SQ1/SQ2)
#DSE6 is included because "tired eyes" is a kind of tiredness
#the other items (DSE1, DSE2, DSE4, DSE5, DSE9) describe only a behaviour
sleep.worded <- c("DSE3", "DSE6", "DSE7", "DSE8")
behaviour.items <- setdiff(dse.items, sleep.worded)

#the dataset gives only the codes 1-5; the labels are the conventional Likert labels (assumed)
likert.labels <- c("Strongly disagree", "Disagree", "Neutral", "Agree", "Strongly agree")


#STEP 3: data cleaning
colSums(is.na(df))

for (item in all.items) {
  wrong <- sum(!(df[[item]] %in% c(1, 2, 3, 4, 5)))
  cat(item, "- values outside 1-5:", wrong, "\n")
}

table(df$Program)
length(table(df$Program))

#match the hand-typed program names to one category
bit      <- c("BIT", "bit", "Business Information Technology",
              "Business information technology", "business information technology")
cs       <- c("CS", "cs", "Computer Science", "Computer science", "Computer Sciencd",
              "Computer Science - Software Engineering", "Computer science - data science")
digital  <- c("Bisnis Digital", "Bisnis digital", "bisnis digital", "Bisinis digital",
              "Business Digital", "business digital")
hotel    <- c("Business Hotel Management", "Business hotel management",
              "business hotel management", "Bisnis hotel management",
              "bisnis hotel management", "bisnis hotel", "business bisnis hotel")
manage   <- c("Management", "management", "Business Management", "Sarjana Manajemen")
psych    <- c("Psychology", "Psycholog", "psikologi")
unknown  <- c("S1")    # "S1" only means "undergraduate", the program is not given

df$Program_clean <- ifelse(df$Program %in% bit, "Business Information Technology",
                    ifelse(df$Program %in% cs, "Computer Science",
                    ifelse(df$Program %in% digital, "Digital Business",
                    ifelse(df$Program %in% hotel, "Hotel Management",
                    ifelse(df$Program %in% manage, "Management",
                    ifelse(df$Program %in% psych, "Psychology",
                    ifelse(df$Program %in% unknown, "Not specified", "Other")))))))

table(df$Program, df$Program_clean)
table(df$Program_clean)
length(table(df$Program_clean))

#identical rows are kept: there is no student ID to prove they are the same person
sum(duplicated(df[, c("Age", "Program_clean", "Semester", all.items)]))

#save the cleaned data
write.csv(df, "Final_outputs/cleaned_data.csv", row.names = FALSE)


#STEP 4: frequency distribution tables
#the answers are ratings (1-5), so they are categories, not measured numbers
freq_table <- function(x) {
  y <- count(x)
  colnames(y) <- c("X", "f")
  n <- sum(y$f)
  y$proportion <- y$f / n
  y$percent <- y$proportion * 100
  y$cf <- cumsum(y$f)
  y$cf_percent <- y$cf / n * 100
  y
}

#full frequency tables of all 15 items (saved as CSV, not repeated in the report)
all.freq <- data.frame()
for (item in all.items) {
  t <- freq_table(df[[item]])
  t$Item <- item
  all.freq <- rbind(all.freq, t)
}
print(all.freq, digits = 3)
write.csv(all.freq, "Final_outputs/frequency_tables.csv", row.names = FALSE)

#frequencies of the demographic variables
freq_table(df$Age)
freq_table(df$Semester)
freq_table(df$Program_clean)


#STEP 5: descriptive statistics for categorical (ordinal) answers
#only the statistics that suit categories are kept:
#  counts of each answer, median, mode and the percentage who agreed (4 or 5)
#removed because they repeat other columns or need interval data:
#  range and IQR (repeat min/max/Q1/Q3), variance (= SD squared), min and max
#  (1 and 5 for almost every item), mean, SD, skewness and kurtosis
#  (treat the codes as measured numbers)
find_mode <- function(x) {
  y <- count(x)
  y$x[y$freq == max(y$freq)]
}

describe <- function(x) {
  f <- sapply(1:5, function(a) sum(x == a))
  data.frame(f1 = f[1], f2 = f[2], f3 = f[3], f4 = f[4], f5 = f[5],
             Median = median(x),
             Mode = find_mode(x)[1],
             Agree_percent = sum(x >= 4) / length(x) * 100)
}

desc <- data.frame()
for (item in all.items) {
  d <- describe(df[[item]])
  d$Item <- item
  desc <- rbind(desc, d)
}
desc <- desc[, c("Item", "f1", "f2", "f3", "f4", "f5", "Median", "Mode", "Agree_percent")]
rownames(desc) <- NULL
print(desc, digits = 3)
write.csv(desc, "Final_outputs/descriptive_statistics.csv", row.names = FALSE)


#STEP 6: spearman correlation
#spearman is used because the answers are on an ordinal (1-5) scale.
#method from week 9: rank the scores (ties get the mean rank), then use the pearson formula on the ranks
spearman <- function(x, y) {
  rx <- rank(x)
  ry <- rank(y)
  SP  <- sum((rx - mean(rx)) * (ry - mean(ry)))   # sum of products
  SSx <- sum((rx - mean(rx))^2)                   # sum of squares of x
  SSy <- sum((ry - mean(ry))^2)                   # sum of squares of y
  SP / sqrt(SSx * SSy)
}

#correlation of every screen-exposure item with the two sleep items
corr <- data.frame()
for (item in dse.items) {
  corr <- rbind(corr, data.frame(Item = item,
                                 rho_SQ1 = spearman(df[[item]], df$SQ1),
                                 rho_SQ2 = spearman(df[[item]], df$SQ2)))
}
#significance test of each correlation (cor.test gives the same rho and its p-value)
#18 tests are done at once, so the p-values are adjusted with the Holm method
corr$p_SQ1 <- sapply(dse.items, function(i) cor.test(df[[i]], df$SQ1, method = "spearman", exact = FALSE)$p.value)
corr$p_SQ2 <- sapply(dse.items, function(i) cor.test(df[[i]], df$SQ2, method = "spearman", exact = FALSE)$p.value)
holm <- p.adjust(c(corr$p_SQ1, corr$p_SQ2), method = "holm")
corr$p_SQ1_holm <- holm[1:9]
corr$p_SQ2_holm <- holm[10:18]
corr$Wording <- ifelse(corr$Item %in% sleep.worded, "mentions sleep or tiredness", "behaviour only")
print(corr, digits = 2)
write.csv(corr, "Final_outputs/spearman_screen_sleep.csv", row.names = FALSE)

#sensitivity check: do the items that describe only a behaviour also go together with poor sleep?
beh <- corr[corr$Item %in% behaviour.items, ]
range(c(beh$rho_SQ1, beh$rho_SQ2))
max(c(beh$p_SQ1_holm, beh$p_SQ2_holm))
range(c(corr$rho_SQ1, corr$rho_SQ2)[corr$Item %in% sleep.worded])

#correlations between the sleep and learning-focus items (for the heatmap)
sf.items <- c(sq.items, lf.items)
corr.sf <- data.frame()
for (a in sf.items) {
  for (b in sf.items) {
    corr.sf <- rbind(corr.sf, data.frame(Item1 = a, Item2 = b, rho = spearman(df[[a]], df[[b]])))
  }
}
print(corr.sf, digits = 2)
write.csv(corr.sf, "Final_outputs/spearman_sleep_focus.csv", row.names = FALSE)

#for verification
cor(df$DSE2, df$SQ1, method = "spearman")
spearman(df$DSE2, df$SQ1)


#STEP 7: sleep answers by bedtime device use (DSE2 groups)
#nobody chose 1 or 2, so the groups are the answers 3, 4 and 5
table(df$DSE2)

groups <- data.frame()
for (g in c(3, 4, 5)) {
  sub <- df[df$DSE2 == g, ]
  groups <- rbind(groups, data.frame(DSE2_answer = g,
                                     n = nrow(sub),
                                     SQ1_median = median(sub$SQ1),
                                     SQ1_agree_percent = sum(sub$SQ1 >= 4) / nrow(sub) * 100,
                                     SQ2_median = median(sub$SQ2),
                                     SQ2_agree_percent = sum(sub$SQ2 >= 4) / nrow(sub) * 100))
}
print(groups, digits = 3)
write.csv(groups, "Final_outputs/sleep_by_DSE2_group.csv", row.names = FALSE)

#contingency tables (DSE2 answer x sleep answer), used for the mosaic plot
table(df$DSE2, df$SQ1)
table(df$DSE2, df$SQ2)

#is the share of "agree" different between the DSE2 groups?
#fisher's exact test is used because some cells of the 3 x 2 table are very small (2 students)
fisher.SQ1 <- fisher.test(table(df$DSE2, df$SQ1 >= 4))$p.value
fisher.SQ2 <- fisher.test(table(df$DSE2, df$SQ2 >= 4))$p.value
fisher.SQ1
fisher.SQ2


#STEP 7b: sensitivity check without the 13 identical rows
#they were kept in the main analysis (no student ID), so here we check whether the results change without them
same <- duplicated(df[, c("Age", "Program_clean", "Semester", all.items)])
u <- df[!same, ]
nrow(u)

sens <- data.frame()
for (item in dse.items) {
  t1 <- cor.test(u[[item]], u$SQ1, method = "spearman", exact = FALSE)
  t2 <- cor.test(u[[item]], u$SQ2, method = "spearman", exact = FALSE)
  sens <- rbind(sens, data.frame(Item = item, rho_SQ1 = t1$estimate, p_SQ1 = t1$p.value,
                                 rho_SQ2 = t2$estimate, p_SQ2 = t2$p.value))
}
holm.u <- p.adjust(c(sens$p_SQ1, sens$p_SQ2), method = "holm")
sens$p_SQ1_holm <- holm.u[1:9]
sens$p_SQ2_holm <- holm.u[10:18]
rownames(sens) <- NULL
print(sens, digits = 2)
write.csv(sens, "Final_outputs/sensitivity_without_identical_rows.csv", row.names = FALSE)

#DSE2 groups without the identical rows
tapply(u$SQ1 >= 4, u$DSE2, mean) * 100
fisher.test(table(u$DSE2, u$SQ1 >= 4))$p.value
fisher.test(table(u$DSE2, u$SQ2 >= 4))$p.value


#STEP 8: graphs with ggplot2
#the answers are categories, so every graph uses them as categories (factor)
#graphs have no titles: the title is the figure caption in the report
#soft, general colours: disagree = light red/orange, neutral = grey, agree = light blue
soft <- c("#E8A9A2", "#F3D1B5", "#E3E3E3", "#B9D3E6", "#86B2D4")
names(soft) <- likert.labels
blue  <- "#5B8DB8"
grey  <- "#A9A9A9"
light <- "#D5DEE6"

#saves a graph; if the first graphics device fails on this computer (for example cairo on a Mac
#without XQuartz), it tries the other devices, so the script never stops at this step
save_fig <- function(file, g, width, height) {
  if (grepl("\\.pdf$", file)) {
    #cairo_pdf is given as a function: ggsave does not know the name "cairo_pdf" as text
    cairo <- function(filename, ...) grDevices::cairo_pdf(filename = filename, ...)
    devices <- if (isTRUE(capabilities("cairo"))) list(cairo, "pdf") else list("pdf")
  } else {
    devices <- list("png", function(filename, ...) grDevices::png(filename, ..., type = "quartz"),
                    function(filename, ...) grDevices::png(filename, ..., type = "Xlib"))
  }
  for (d in devices) {
    ok <- tryCatch({
      withCallingHandlers(ggsave(file, g, width = width, height = height, dpi = 300, device = d),
        warning = function(w) if (grepl("cairo", conditionMessage(w), ignore.case = TRUE)) stop("Cairo unavailable"))
      file.exists(file) && file.size(file) > 0
    }, error = function(e) FALSE)
    if (ok) return(invisible(TRUE))
  }
  message("Could not save ", file, ": please update R and ggplot2")
}

#shows a graph in the Plots pane; if the pane fails (e.g. too small), the script still goes on
#and the graph is still saved to Final_outputs with ggsave
show_plot <- function(g) {
  tryCatch(print(g), error = function(e) message("Plot not shown on screen (", conditionMessage(e), "), it is still saved to Final_outputs"))
}

#the figures are made 3.5 inches wide = one column of the IEEE two-column paper
theme_paper <- theme_bw(base_size = 9) +
  theme(panel.grid.minor = element_blank(),
        legend.position = "bottom",
        legend.key.size = unit(0.3, "cm"),
        legend.text = element_text(size = 7),
        legend.title = element_blank(),
        strip.background = element_rect(fill = "#F2F2F2"))

#figure 1: diverging stacked bar chart (Likert chart) of the 11 main items
#disagree answers go to the left of 0, agree answers to the right, neutral is split in the middle
div <- data.frame()
for (item in main.items) {
  p <- sapply(1:5, function(a) sum(df[[item]] == a)) / nrow(df) * 100
  left <- c(-p[1] - p[2] - p[3] / 2, -p[2] - p[3] / 2, -p[3] / 2, p[3] / 2, p[3] / 2 + p[4])
  div <- rbind(div, data.frame(Item = item, Answer = likert.labels,
                               xmin = left, xmax = left + p,
                               agree = p[4] + p[5]))
}
div$Answer <- factor(div$Answer, levels = likert.labels)
div$Item <- factor(div$Item, levels = rev(main.items))
div$y <- as.numeric(div$Item)
agree.lab <- unique(div[, c("Item", "y", "agree")])

g1 <- ggplot(div) +
  geom_rect(aes(xmin = xmin, xmax = xmax, ymin = y - 0.38, ymax = y + 0.38, fill = Answer)) +
  geom_vline(xintercept = 0, colour = "grey40", linewidth = 0.3) +
  geom_text(data = agree.lab, aes(x = 103, y = y, label = paste0(round(agree), "%")),
            size = 2.4, hjust = 0, colour = "grey25") +
  scale_fill_manual(values = soft) +
  scale_y_continuous(breaks = 1:11, labels = levels(div$Item), expand = c(0.02, 0)) +
  scale_x_continuous(limits = c(-50, 115), breaks = c(-40, -20, 0, 20, 40, 60, 80, 100),
                     labels = c("40", "20", "0", "20", "40", "60", "80", "100")) +
  xlab("Percentage of students") +
  ylab(NULL) +
  guides(fill = guide_legend(nrow = 2)) +
  theme_paper +
  theme(panel.grid.major.y = element_blank())
show_plot(g1)

#figure 2: lollipop chart of the study programs after cleaning
prog <- data.frame(table(df$Program_clean))
colnames(prog) <- c("Program", "f")
prog <- prog[order(prog$f), ]
prog$Program <- factor(prog$Program, levels = prog$Program)

g2 <- ggplot(prog, aes(x = Program, y = f)) +
  geom_segment(aes(xend = Program, y = 0, yend = f), colour = light, linewidth = 1) +
  geom_point(colour = blue, size = 2.5) +
  geom_text(aes(y = f + 2.5, label = f), size = 2.6, colour = "grey25") +
  coord_flip() +
  scale_y_continuous(limits = c(0, 44), expand = c(0, 0)) +
  xlab(NULL) +
  ylab("Number of students") +
  theme_paper +
  theme(panel.grid.major.y = element_blank())
show_plot(g2)

#figure 3: lollipop chart of the spearman correlations, sorted, sleep-worded items marked
corr.long <- pivot_longer(corr, cols = c("rho_SQ1", "rho_SQ2"),
                          names_to = "Sleep_item", values_to = "rho")
corr.long$Sleep_item <- ifelse(corr.long$Sleep_item == "rho_SQ1",
                               "SQ1: wake up tired", "SQ2: less restful sleep")
corr.long$Wording <- ifelse(corr.long$Item %in% sleep.worded,
                            "Mentions sleep or tiredness", "Behaviour only")
corr.long$Item <- factor(corr.long$Item, levels = corr$Item[order(corr$rho_SQ1)])

g3 <- ggplot(corr.long, aes(x = Item, y = rho)) +
  geom_segment(aes(xend = Item, y = 0, yend = rho), colour = light, linewidth = 1) +
  geom_point(aes(colour = Wording), size = 2.5) +
  facet_wrap(~ Sleep_item) +
  coord_flip() +
  scale_colour_manual(values = c("Mentions sleep or tiredness" = grey,
                                 "Behaviour only" = blue)) +
  scale_y_continuous(limits = c(0, 0.78), breaks = c(0, 0.2, 0.4, 0.6)) +
  xlab(NULL) +
  ylab("Spearman rho") +
  theme_paper +
  theme(panel.grid.major.y = element_blank(), panel.spacing = unit(0.4, "cm"))
show_plot(g3)

#figure 4: mosaic plot of DSE2 and the sleep items
#the width of each column = share of students in the DSE2 group
#the height of each box   = share of the sleep answer inside that group
mosaic <- data.frame()
for (s in c("SQ1", "SQ2")) {
  xmin <- 0
  for (g in c(3, 4, 5)) {
    sub <- df[df$DSE2 == g, ]
    width <- nrow(sub) / nrow(df)
    ymin <- 0
    for (a in c(1, 2, 3, 4, 5)) {
      height <- sum(sub[[s]] == a) / nrow(sub)
      mosaic <- rbind(mosaic, data.frame(Sleep_item = s, DSE2 = g, Answer = likert.labels[a],
                                         xmin = xmin, xmax = xmin + width,
                                         ymin = ymin, ymax = ymin + height))
      ymin <- ymin + height
    }
    xmin <- xmin + width
  }
}
mosaic$Answer <- factor(mosaic$Answer, levels = likert.labels)
mosaic$Sleep_item <- ifelse(mosaic$Sleep_item == "SQ1", "SQ1: wake up tired", "SQ2: less restful sleep")
mosaic$x_middle <- (mosaic$xmin + mosaic$xmax) / 2
#percentage labels only in boxes that are big enough to read
mosaic$label <- ifelse(mosaic$ymax - mosaic$ymin >= 0.12,
                       paste0(round((mosaic$ymax - mosaic$ymin) * 100), "%"), "")
x.lab <- unique(mosaic[, c("DSE2", "x_middle")])
x.lab$n <- as.vector(table(df$DSE2))

g4 <- ggplot(mosaic) +
  geom_rect(aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = Answer),
            colour = "white", linewidth = 0.5) +
  geom_text(aes(x = x_middle, y = (ymin + ymax) / 2, label = label), size = 2.3, colour = "grey20") +
  facet_wrap(~ Sleep_item) +
  scale_fill_manual(values = soft) +
  scale_x_continuous(breaks = x.lab$x_middle, labels = paste0(x.lab$DSE2, "\n(n=", x.lab$n, ")"),
                     expand = c(0, 0)) +
  scale_y_continuous(labels = function(v) paste0(v * 100, "%"), expand = c(0, 0)) +
  xlab("DSE2 answer (column width = group size)") +
  ylab("Share of sleep answers") +
  guides(fill = guide_legend(nrow = 2)) +
  theme_paper +
  theme(panel.grid = element_blank())
show_plot(g4)

#figure 5: heatmap of the spearman correlations between the sleep and learning-focus items
#only the lower triangle is drawn, because the upper one repeats it
corr.sf$Item1 <- factor(corr.sf$Item1, levels = sf.items)
corr.sf$Item2 <- factor(corr.sf$Item2, levels = rev(sf.items))
heat <- corr.sf[as.numeric(corr.sf$Item1) < (7 - as.numeric(corr.sf$Item2)), ]

g5 <- ggplot(heat, aes(x = Item1, y = Item2, fill = rho)) +
  geom_tile(colour = "white", linewidth = 0.8) +
  geom_text(aes(label = sprintf("%.2f", rho)), size = 2.8) +
  scale_fill_gradient(low = "#EEF3F8", high = "#5B8DB8", limits = c(0.4, 0.9),
                      name = "Spearman rho") +
  xlab(NULL) +
  ylab(NULL) +
  theme_paper +
  theme(panel.grid = element_blank(),
        legend.title = element_text(size = 7, vjust = 0.85),
        legend.key.width = unit(0.36, "cm"))
# Use a single row of colour keys for compatibility across ggplot2 versions.
g5 <- g5 + guides(fill = guide_legend(nrow = 1, title.position = "top"))
show_plot(g5)

#save graphs (3.5 inches = one IEEE column)
save_fig("Final_outputs/Figure1_likert.png", g1, width = 3.5, height = 3.3)
save_fig("Final_outputs/Figure2_lollipop_programs.png", g2, width = 3.5, height = 2.2)
save_fig("Final_outputs/Figure3_lollipop_spearman.png", g3, width = 3.5, height = 2.9)
save_fig("Final_outputs/Figure4_mosaic.png", g4, width = 3.5, height = 2.9)
save_fig("Final_outputs/Figure5_heatmap.png", g5, width = 3.5, height = 2.5)


#STEP 9: graphical abstract (one picture that summarises the project)
#reading order: title -> 1 data -> 2 method -> 3 result -> key finding
#bars = percentage of students who agreed with SQ1 (wake up tired), in each DSE2 group
ga <- data.frame(group = likert.labels[groups$DSE2_answer],
                 percent = groups$SQ1_agree_percent,
                 n = groups$n)
ga$x <- c(5.25, 6.45, 7.65)
ga$fill <- c("#E3E3E3", "#B9D3E6", "#5B8DB8")
dark <- "#2F5D86"
beh.range <- sprintf("%.2f to %.2f", min(beh$rho_SQ1, beh$rho_SQ2), max(beh$rho_SQ1, beh$rho_SQ2))

g6 <- ggplot() +
  #title band
  annotate("rect", xmin = 0, xmax = 12.8, ymin = 104, ymax = 122, fill = dark) +
  annotate("text", x = 0.35, y = 113, hjust = 0, colour = "white", fontface = "bold", size = 6,
           label = "Bedtime screen use and tired mornings among university students") +
  #panel 1 + 2: data and method
  annotate("rect", xmin = 0.2, xmax = 3.75, ymin = 2, ymax = 98, fill = "#F4F7FA", colour = "#C9D6E2") +
  annotate("text", x = 0.45, y = 91, hjust = 0, label = "1  DATA", fontface = "bold", size = 3.6, colour = dark) +
  annotate("text", x = 0.45, y = 78, hjust = 0, label = "105", fontface = "bold", size = 10, colour = dark) +
  annotate("text", x = 1.6, y = 78, hjust = 0, size = 3.5, lineheight = 0.9,
           label = "students,\nopen survey (Zenodo)") +
  annotate("text", x = 0.45, y = 64, hjust = 0, size = 3.5,
           label = "15 Likert items: screen use,\nsleep, learning focus") +
  annotate("segment", x = 0.45, xend = 3.5, y = 52, yend = 52, colour = "#C9D6E2") +
  annotate("text", x = 0.45, y = 44, hjust = 0, label = "2  METHOD (R)", fontface = "bold", size = 3.6, colour = dark) +
  annotate("text", x = 0.45, y = 27, hjust = 0, size = 3.5, lineheight = 1.05,
           label = "answers treated as categories\nSpearman correlation\nLikert chart, mosaic plot,\nlollipop charts, heatmap") +
  #arrows between the panels
  annotate("segment", x = 3.85, xend = 4.3, y = 50, yend = 50, colour = dark, linewidth = 1,
           arrow = arrow(length = unit(0.18, "cm"), type = "closed")) +
  annotate("segment", x = 8.45, xend = 8.9, y = 50, yend = 50, colour = dark, linewidth = 1,
           arrow = arrow(length = unit(0.18, "cm"), type = "closed")) +
  #panel 3: result
  annotate("text", x = 4.5, y = 91, hjust = 0, label = "3  RESULT", fontface = "bold", size = 3.6, colour = dark) +
  annotate("text", x = 6.45, y = 82, size = 3.7, fontface = "bold", label = "Students who wake up tired") +
  geom_rect(data = ga, aes(xmin = x - 0.45, xmax = x + 0.45, ymin = 20, ymax = 20 + percent * 0.65),
            fill = ga$fill) +
  geom_text(data = ga, aes(x = x, y = 24 + percent * 0.65, label = paste0(round(percent), "%")),
            size = c(4.5, 4.5, 6.5), fontface = "bold", colour = c("grey35", "grey20", dark)) +
  geom_text(data = ga, aes(x = x, y = 13, label = group), size = 3.2, fontface = "bold") +
  geom_text(data = ga, aes(x = x, y = 7.5, label = paste0("n = ", n)), size = 2.9, colour = "grey35") +
  annotate("text", x = 6.45, y = 1, size = 3.1, fontface = "italic", colour = "grey30",
           label = "\"I use devices close to bedtime\"") +
  #panel 4: key finding
  annotate("rect", xmin = 9.05, xmax = 12.6, ymin = 2, ymax = 98, fill = dark) +
  annotate("text", x = 9.3, y = 91, hjust = 0, label = "KEY FINDING", fontface = "bold", size = 3.6, colour = "#B9D3E6") +
  annotate("text", x = 9.3, y = 76, hjust = 0, label = paste0(round(ga$percent[3]), "%"), fontface = "bold", size = 12, colour = "white") +
  annotate("text", x = 9.3, y = 58, hjust = 0, size = 3.2, colour = "white", lineheight = 1,
           label = "of students who strongly agree that\nthey use their device until close to\nbedtime wake up tired") +
  annotate("text", x = 9.3, y = 43, hjust = 0, size = 3.2, colour = "white",
           label = paste0("vs ", round(ga$percent[1]), "% of those who answered neutral")) +
  annotate("text", x = 9.3, y = 26, hjust = 0, size = 3.2, colour = "white", lineheight = 1,
           label = paste0("Also positive for items that\ndescribe only a behaviour\n(rho = ", beh.range, ")")) +
  annotate("text", x = 9.3, y = 11, hjust = 0, size = 3.1, fontface = "italic", colour = "#B9D3E6",
           label = "association, not causation") +
  scale_x_continuous(limits = c(0, 12.8), expand = c(0, 0)) +
  scale_y_continuous(limits = c(-3, 122), expand = c(0, 0)) +
  theme_void() +
  theme(plot.background = element_rect(fill = "white", colour = NA))
show_plot(g6)

save_fig("Final_outputs/Graphical_abstract.png", g6, width = 11, height = 4.8)


#STEP 10: vector (PDF) versions of the figures for the LaTeX report
#the IEEE recommends vector graphics for charts, so they stay sharp when zoomed or printed
#cairo_pdf embeds the fonts; save_fig uses the normal pdf device if cairo does not work
save_fig("Final_outputs/Figure1_likert.pdf", g1, width = 3.5, height = 3.3)
save_fig("Final_outputs/Figure2_lollipop_programs.pdf", g2, width = 3.5, height = 2.2)
save_fig("Final_outputs/Figure3_lollipop_spearman.pdf", g3, width = 3.5, height = 2.9)
save_fig("Final_outputs/Figure4_mosaic.pdf", g4, width = 3.5, height = 2.9)
save_fig("Final_outputs/Figure5_heatmap.pdf", g5, width = 3.5, height = 2.5)
save_fig("Final_outputs/Graphical_abstract.pdf", g6, width = 11, height = 4.8)
