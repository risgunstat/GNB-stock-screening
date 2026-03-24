# Set seed for reproducibility
set.seed(123)

## ------------ Install Packages ------------
if (!require("pacman")) install.packages("pacman")
pacman::p_load(readxl, quantmod, dplyr, TTR, lubridate, tidyr, e1071, ggplot2, caret)

## ------------ Data Teknikal ------------
# ------------ Scraping Data ------------
sdate = as.Date("2024-01-01")
edate = as.Date("2025-10-01")

symbols_all = c(
  '^JKSE', 'ANTM.JK', 'ASII.JK', 'AUTO.JK', 'AVIA.JK', 'BBCA.JK', 'BBNI.JK',
  'BBRI.JK', 'BBTN.JK', 'BMRI.JK', 'DSNG.JK', 'EMTK.JK', 'ICBP.JK', 'INCO.JK',
  'INDF.JK', 'INTP.JK', 'JSMR.JK', 'KLBF.JK', 'MTEL.JK', 'PGEO.JK', 'SIDO.JK',
  'SMGR.JK', 'SMSM.JK', 'SSMS.JK', 'UNTR.JK', 'UNVR.JK'
)

# Add error handling for data scraping
tryCatch({
  getSymbols(symbols_all, src = "yahoo", from = sdate, to = edate, auto.assign = TRUE, warnings = FALSE)
  if (!exists("^JKSE") && exists("JKSE")) assign("^JKSE", JKSE)  # Workaround for ^JKSE
}, error = function(e) {
  stop("Error in data scraping: ", e$message, ". Check internet or ticker availability.")
})

merge_stock_data = function(symbols, type = "Close") {
  merged_xts = do.call(merge, lapply(symbols, function(sym) {
    tryCatch({
      dat = get(sym)
      col = dat[, grep(paste0(type, "$"), colnames(dat), value = TRUE)[1]]
      colnames(col) = gsub("\\^|\\.JK", "", sym)
      return(col)
    }, error = function(e) NULL)
  }))
  df = data.frame(Date = index(merged_xts), coredata(merged_xts))
  return(na.omit(df))
}

data_close = merge_stock_data(symbols_all, "Close")
data_volume = merge_stock_data(symbols_all, "Volume")

# ------------ Perhitungan ------------
get_period = function(date) {
  y = year(date)
  m = month(date)
  case_when(
    m %in% 1:3   ~ paste0("Q1_", y),
    m %in% 4:6   ~ paste0("Q2_", y),
    m %in% 7:9   ~ paste0("Q3_", y),
    m %in% 10:12 ~ paste0("Q4_", y)
  )
}

calculate_daily_technicals = function(price, market_price, volume) {
  macd_vals = MACD(price, nFast = 12, nSlow = 26, nSig = 9, maType = EMA)
  return_val = diff(log(price))
  marketreturn_val = diff(log(market_price))
  beta_vals = cov(return_val, marketreturn_val, use = "complete.obs") / var(marketreturn_val, na.rm = TRUE)
  
  df = data.frame(
    Date = index(price),
    Price = as.numeric(price),
    Volume = as.numeric(volume),
    LogReturn = as.numeric(return_val),
    Beta = as.numeric(beta_vals),
    MA20 = as.numeric(SMA(price, 20)),
    RSI = as.numeric(RSI(price, 14)),
    MACD = as.numeric(macd_vals$macd),
    Signal = as.numeric(macd_vals$signal)
  )
  return(df)
}

symbols_saham = colnames(data_close)[-1]
list_results = list()

for (sym in symbols_saham) {
  price_xts = xts(data_close[[sym]], order.by = data_close$Date)
  volume_xts = xts(data_volume[[sym]], order.by = data_volume$Date)
  marketprice_xts = xts(data_close$JKSE, order.by = data_close$Date)
  
  daily_data = calculate_daily_technicals(price_xts, marketprice_xts, volume_xts)
  daily_data$Period = get_period(daily_data$Date)
  summary_period = daily_data %>%
    group_by(Period) %>%
    summarise(across(
      c(LogReturn, Volume, Price, Beta, MA20, RSI, MACD),
      ~ mean(.x, na.rm = TRUE),
      .names = "Avg_{.col}"
    ), .groups = "drop")
  
  summary_period$Stock = sym
  list_results[[sym]] = summary_period
}

data_teknikal = bind_rows(list_results) %>% filter(Stock != "JKSE")

data_teknikal = data_teknikal %>%
  mutate(
    Year = as.numeric(sub(".*_(\\d+)", "\\1", Period)),
    Quarter = as.numeric(sub("Q(\\d+)_.*", "\\1", Period))
  ) %>%
  arrange(Stock, Year, Quarter) %>%
  group_by(Stock) %>%
  mutate(
    Label_NextReturn = lead(Avg_LogReturn),
    Label = ifelse(Label_NextReturn > 0, 1, 0)
  ) %>%
  ungroup() %>%
  na.omit() 

periode_target = c("Q1_2024", "Q2_2024", "Q3_2024", "Q4_2024", "Q1_2025", "Q2_2025")
data_teknikal = filter(data_teknikal, Period %in% periode_target)

data_split = split(data_teknikal, data_teknikal$Period)
names(data_split) = paste0("dataTeknikal", gsub("_", "", names(data_split)))
list2env(data_split, .GlobalEnv)

str(dataTeknikalQ12024)

# 📗 DESCRIPTIVE STATISTICS TECHNICAL
teknikal_list <- list(
  Q1_2024 = dataTeknikalQ12024,
  Q2_2024 = dataTeknikalQ22024,
  Q3_2024 = dataTeknikalQ32024,
  Q4_2024 = dataTeknikalQ42024,
  Q1_2025 = dataTeknikalQ12025,
  Q2_2025 = dataTeknikalQ22025
)

cols_tech <- c("Avg_LogReturn", "Avg_Volume", "Avg_Price", "Avg_Beta",
               "Avg_MA20", "Avg_RSI", "Avg_MACD")

desc_teknikal <- lapply(names(teknikal_list), function(period) {
  df <- teknikal_list[[period]]
  df %>%
    summarise(across(all_of(cols_tech),
                     list(
                       Mean = ~mean(.x, na.rm = TRUE),
                       Min = ~min(.x, na.rm = TRUE),
                       Max = ~max(.x, na.rm = TRUE)
                     ),
                     .names = "{col}_{fn}")) %>%
    mutate(Period = period) %>%
    relocate(Period)
}) %>%
  bind_rows()

cat("\n📗 Descriptive Summary: Technical Indicators\n")
print(desc_teknikal)

# ------------ Data Fundamental ------------
file = "C:/Users/user/Downloads/Data Fundamental SRIKEHATI.xlsx"
sheets = c("Q1 2024", "Q2 2024", "Q3 2024", "Q4 2024", "Q1 2025", "Q2 2025")
cols_use = c("Stock", "PBV", "ROA", "Debt/Equity", "EPS")

data_list = lapply(sheets, function(s) {
  tryCatch({
    df = read_excel(file, sheet = s)
    df_selected = dplyr::select(df, dplyr::any_of(cols_use))
    if (!all(cols_use %in% colnames(df_selected))) {
      warning("Missing columns in sheet ", s, ". Skipping.")
      return(NULL)
    }
    df_selected$Periode = s
    return(df_selected)
  }, error = function(e) {
    warning("Error reading sheet ", s, ": ", e$message)
    return(NULL)
  })
})

names(data_list) = paste0("dataFundamental", gsub(" ", "", sheets))
list2env(data_list, .GlobalEnv)

head(dataFundamentalQ12024)
str(dataFundamentalQ12024)

library(dplyr)

# DESCRIPTIVE STATISTICS FUNDAMENTAL
fundamental_list <- list(
  Q1_2024 = dataFundamentalQ12024,
  Q2_2024 = dataFundamentalQ22024,
  Q3_2024 = dataFundamentalQ32024,
  Q4_2024 = dataFundamentalQ42024,
  Q1_2025 = dataFundamentalQ12025,
  Q2_2025 = dataFundamentalQ22025
)

cols_fund <- c("PBV", "ROA", "Debt/Equity", "EPS")

desc_fundamental <- lapply(names(fundamental_list), function(period) {
  df <- fundamental_list[[period]]
  df %>%
    summarise(across(all_of(cols_fund),
                     list(
                       Mean = ~mean(.x, na.rm = TRUE),
                       Min = ~min(.x, na.rm = TRUE),
                       Max = ~max(.x, na.rm = TRUE)
                     ),
                     .names = "{col}_{fn}")) %>%
    mutate(Period = period) %>%
    relocate(Period)
}) %>%
  bind_rows()

cat("\n📘 Descriptive Summary: Fundamental Ratios\n")
print(desc_fundamental)

library(openxlsx)
write.xlsx(list(Fundamental = desc_fundamental,
                Technical = desc_teknikal),
           "Descriptive_summary_period.xlsx",
           rowNames = FALSE)

# ------------ Gabungan Data ------------
merge_data = function(data_fundamental, data_teknikal) {
  fundamental_vars = c("Stock", "PBV", "ROA", "Debt/Equity", "EPS")
  teknikal_vars = c("Stock", "Avg_LogReturn", "Avg_Volume", "Avg_Price", "Avg_Beta", "Avg_MA20", "Avg_RSI", "Avg_MACD", "Label")
  df_fund = data_fundamental %>% select(any_of(fundamental_vars))
  df_tech = data_teknikal %>% select(any_of(teknikal_vars))
  merged = merge(df_fund, df_tech, by = "Stock", all = FALSE)
  # Scaling Data 
  numeric_cols = setdiff(names(merged), c("Stock", "Label"))
  merged[numeric_cols] = lapply(merged[numeric_cols], function(col) {
    if (sd(col, na.rm = TRUE) == 0) col else scale(col)
  })
  return(na.omit(merged))  # Ensure no NAs
}

dataKlasifikasiQ12024 = merge_data(dataFundamentalQ12024, dataTeknikalQ12024)
dataKlasifikasiQ22024 = merge_data(dataFundamentalQ22024, dataTeknikalQ22024)
dataKlasifikasiQ32024 = merge_data(dataFundamentalQ32024, dataTeknikalQ32024)
dataKlasifikasiQ42024 = merge_data(dataFundamentalQ42024, dataTeknikalQ42024)
dataKlasifikasiQ12025 = merge_data(dataFundamentalQ12025, dataTeknikalQ12025)
dataKlasifikasiQ22025 = merge_data(dataFundamentalQ22025, dataTeknikalQ22025)

str(dataKlasifikasiQ12024)
periods <- c("Q1_2024","Q2_2024","Q3_2024","Q4_2024","Q1_2025","Q2_2025")
datasets <- list(dataKlasifikasiQ12024,dataKlasifikasiQ22024,dataKlasifikasiQ32024,
                 dataKlasifikasiQ42024,dataKlasifikasiQ12025,dataKlasifikasiQ22025)
datasets
label_summary <- data.frame(Period=periods,
                            Label_1=sapply(datasets,\(x) sum(x$Label==1,na.rm=TRUE)),
                            Label_0=sapply(datasets,\(x) sum(x$Label==0,na.rm=TRUE)))
label_summary$Total <- label_summary$Label_1 + label_summary$Label_0
print(label_summary)

# ------------ Training Classification ------------

periods = c("Q12024", "Q22024", "Q32024", "Q42024", "Q12025")
full_features = c("PBV", "ROA", "Debt/Equity", "EPS", 
                  "Avg_LogReturn", "Avg_Volume", "Avg_Price",
                  "Avg_Beta", "Avg_MA20", "Avg_RSI", "Avg_MACD")

importance_all = list()
accuracy_results = data.frame(Period = character(), Accuracy = numeric(), stringsAsFactors = FALSE)
plot_list = list()
conf_matrix_list = list()

metrics_results = data.frame(
  Period = character(),
  Accuracy = numeric(),
  Sensitivity = numeric(),
  Specificity = numeric(),
  stringsAsFactors = FALSE
)

for (nm in periods) {
  cat("\n🔵 PERIOD:", nm)
  
  df_name = paste0("dataKlasifikasi", nm)
  if (!exists(df_name)) {
    warning("Data for ", nm, " not found. Skipping.")
    next
  }
  
  df = get(df_name) %>% na.omit()
  train_df = df[, c(full_features, "Label")]
  train_df$Label = as.factor(train_df$Label)
  
  # ---- Train GNB Model ----
  train_model_gnb = naiveBayes(Label ~ ., data = train_df)
  pred = predict(train_model_gnb, train_df[, full_features])
  
  cm = confusionMatrix(pred, train_df$Label, positive = "1")
  conf_matrix_list[[nm]] <- cm
  
  cat("\n Confusion Matrix for", nm, ":\n")
  print(cm$table)
  
  # ---- METRICS ----
  acc  = round(cm$overall['Accuracy'] * 100, 2)
  sens = round(cm$byClass["Sensitivity"] * 100, 2)
  spec = round(cm$byClass["Specificity"] * 100, 2)
  
  metrics_results = rbind(metrics_results, data.frame(
    Period = nm,
    Accuracy = acc,
    Sensitivity = sens,
    Specificity = spec
  ))
  
  cat("\nAccuracy:", acc, "%")
  cat("\nSensitivity:", sens, "%")
  cat("\nSpecificity:", spec, "%\n")
  
  # ---- Feature Importance ----
  df_class0 = df %>% filter(Label == 0)
  df_class1 = df %>% filter(Label == 1)
  
  mean_diff = sapply(full_features, function(var) {
    mean(df_class1[[var]], na.rm = TRUE) - mean(df_class0[[var]], na.rm = TRUE)
  })
  
  importance_df = data.frame(
    Feature = full_features,
    MeanDifference = mean_diff,
    Importance = abs(scale(mean_diff)),
    Period = nm
  ) %>% arrange(desc(Importance))
  
  importance_all[[nm]] = importance_df
  
  plotss = ggplot(importance_df, aes(x = reorder(Feature, Importance), y = Importance, fill = Feature)) +
    geom_col(fill = "firebrick3", show.legend = FALSE) +
    coord_flip() +
    labs(
      title = paste0(
        nm, " | Acc:", acc, "%\n",
        "Sens:", sens, "% | Spec:", spec, "%"
      ),
      x = "Feature", 
      y = "Relative Importance"
    ) +
    theme_minimal(base_size = 10) +
    theme(
      plot.title = element_text(hjust = 0.5)
    )
  
  plot_list[[nm]] = plotss
}

# ---- COMBINE PLOTS ----
library(grid)
main_title = textGrob(
  "Feature Importance per Period",
  gp = gpar(fontsize = 14, fontface = "bold", hjust = 0.5)
)

gridExtra::grid.arrange(
  grobs = plot_list, 
  ncol = 3, 
  nrow = 2, 
  top = main_title 
)

cat("\n\n📊 Model Performance Summary per Period:\n")
print(metrics_results)

# ------------ HEATMAP CONFUSION MATRIX ------------
heatmap_list <- list()

for (nm in names(conf_matrix_list)) {
  cm <- conf_matrix_list[[nm]]$table
  df_cm <- as.data.frame(cm)
  colnames(df_cm) <- c("Prediction", "Actual", "Freq")
  
  df_cm$Actual <- factor(df_cm$Actual, levels = c("1", "0"))
  df_cm$Prediction <- factor(df_cm$Prediction, levels = c("1", "0"))
  
  heatmap_list[[nm]] <- ggplot(df_cm, aes(x = Actual, y = Prediction, fill = Freq)) +
    geom_tile(color = "white") +
    geom_text(aes(label = Freq), size = 6, fontface = "bold") +
    scale_fill_gradient(low = "skyblue", high = "firebrick3") +
    labs(title = paste(nm),
         x = "Actual Label",
         y = "Predicted Label",
         fill = "Count") +
    scale_x_discrete(position = "top") +
    scale_y_discrete(limits = rev(levels(df_cm$Prediction))) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(hjust = 0.5))}

gridExtra::grid.arrange(
  grobs = heatmap_list,
  ncol = 3,
  nrow = 2,
  top = textGrob(
    "Confusion Matrix Heatmaps per Period",
    gp = gpar(fontsize = 15, fontface = "bold")
  ))

# ------------ Summary of Results ------------

cat("\n\n📊 Accuracy Summary per Period:\n")
print(accuracy_results)

importance_combined = bind_rows(importance_all)
avg_importance = importance_combined %>%
  group_by(Feature) %>%
  summarise(Avg_Importance = mean(Importance, na.rm = TRUE)) %>%
  arrange(desc(Avg_Importance))

cat("\n\n📊 Average Feature Importance Across All Periods:\n")
print(avg_importance)

top_features = head(avg_importance$Feature, 5)
cat("\nTop 5 features selected for final model:\n")
print(top_features)

# ------------ Testing Classification ------------
train_data = bind_rows(
  dataKlasifikasiQ12024, dataKlasifikasiQ22024, dataKlasifikasiQ32024,
  dataKlasifikasiQ42024, dataKlasifikasiQ12025
) %>% na.omit()
train_data$Label = as.factor(train_data$Label)

test_data = dataKlasifikasiQ22025
if ("Label" %in% names(test_data)) {
  test_data_actual_label = test_data$Label
  test_data$Label = NULL
}

formula_gnb = as.formula(paste("Label ~", paste(top_features, collapse = " + ")))
model_gnb = naiveBayes(formula_gnb, data = train_data)

pred = predict(model_gnb, newdata = test_data[, top_features], type = "class")
prob = predict(model_gnb, newdata = test_data[, top_features], type = "raw")

results = test_data %>%
  select(Stock) %>%
  mutate(
    Predicted_Label = pred,
    Prob_Label0 = round(prob[, 1], 3),
    Prob_Label1 = round(prob[, 2], 3)
  ) %>%
  arrange(desc(Prob_Label1))

cat("\n📈 Predicted stocks (Q2_2025) ranked by Prob(Label=1):\n")
print(results)

cat("\n📈 Stocks predicted as Label=1 (investable) for Q2_2025:\n")
print(results %>% filter(Predicted_Label == 1) %>% pull(Stock))

cat("\n📉 Stocks predicted as Label=0 (not investable) for Q2_2025:\n")
print(results %>% filter(Predicted_Label == 0) %>% pull(Stock))

## ------------ PORTFOLIO SIMULATION (JUL–SEP 2025) ------------

start_date <- as.Date("2025-07-01")
end_date   <- as.Date("2025-09-30")
initial_capital <- 100000000  

label1_stocks <- results %>% filter(Predicted_Label == 1) %>% pull(Stock)
label0_stocks <- results %>% filter(Predicted_Label == 0) %>% pull(Stock)

prices_period <- data_close %>%
  filter(Date >= start_date & Date <= end_date)

simulate_portfolio_price <- function(price_data, stock_list, capital) {
  stock_cols <- intersect(stock_list, colnames(price_data))
  if (length(stock_cols) == 0) return(NULL)
  
  subset_prices <- price_data[, c("Date", stock_cols)]
  price_start <- subset_prices[1, stock_cols, drop = FALSE]
  
  weights <- rep(1 / length(stock_cols), length(stock_cols))
  
  growth <- as.data.frame(subset_prices)
  growth$PortfolioValue <- NA
  
  for (i in 1:nrow(growth)) {
    price_change <- (as.numeric(growth[i, stock_cols]) / as.numeric(price_start)) - 1
    growth$PortfolioValue[i] <- capital * (1 + sum(weights * price_change, na.rm = TRUE))
  }
  
  return(growth[, c("Date", "PortfolioValue")])
}

portfolio_label1 <- simulate_portfolio_price(prices_period, label1_stocks, initial_capital)
portfolio_label0 <- simulate_portfolio_price(prices_period, label0_stocks, initial_capital)

ihsg_prices <- prices_period %>% select(Date, JKSE)
ihsg_start <- ihsg_prices$JKSE[1]
ihsg_growth <- ihsg_prices %>%
  mutate(PortfolioValue = initial_capital * (JKSE / ihsg_start),
         Type = "IHSG Benchmark") %>%
  select(Date, PortfolioValue, Type)

portfolio_label1$Type <- "Label 1 (Investable)"
portfolio_label0$Type <- "Label 0 (Non-investable)"

portfolios_all <- bind_rows(portfolio_label1, portfolio_label0, ihsg_growth)

ggplot(portfolios_all, aes(x = Date, y = PortfolioValue, color = Type)) +
  geom_line(linewidth = 1.2) + 
  
  scale_y_continuous(labels = scales::label_number(
    prefix = "Rp ", 
    big.mark = ".", 
    decimal.mark = ","
  )) +
  
  scale_color_manual(values = c(
    "Label 1 (Investable)" = "#2E8B57", 
    "Label 0 (Non-investable)" = "#CD2626", 
    "IHSG Benchmark" = "#0000FF"
  )) +
  
  labs(
    title = "Portfolio Simulation Q3 2025: July–Sep 2025",
    subtitle = "Initial Capital: Rp 100,000,000", 
    x = "Date",
    y = "Portfolio Value",
    color = "Strategy Type"
  ) +
  
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5),
    legend.position = "top",
    panel.grid.minor = element_blank()
  )

final_values <- portfolios_all %>%
  group_by(Type) %>%
  summarise(
    FinalValue_Raw = last(PortfolioValue),
    Return_Pct = round(((last(PortfolioValue) / first(PortfolioValue)) - 1) * 100, 2)
  ) %>%
  mutate(
    FinalValue_Formatted = paste0("Rp ", scales::comma(FinalValue_Raw, big.mark = ".", decimal.mark = ","))
  ) %>%
  select(Type, FinalValue_Formatted, Return_Pct)

cat("\n📈 Final Portfolio Summary (Jul–Sep 2025):\n")
print(final_values)

## ------------ FINAL STATISTICAL VALIDATION VS IHSG BENCHMARK ------------

stats_summary_final <- data.frame()

for (period_name in names(periods_data)) {
  info <- periods_data[[period_name]]
  
  prices_period_stats <- data_close %>%
    filter(Date >= as.Date(info$start) & Date <= as.Date(info$end))
  
  if(nrow(prices_period_stats) < 2) next
  
  indiv_returns_period <- prices_period_stats %>%
    summarise(across(-Date, ~ (last(.x) / first(.x) - 1))) %>%
    pivot_longer(cols = everything(), names_to = "Stock", values_to = "ReturnVal")
  
  ret_l1 <- indiv_returns_period %>% filter(Stock %in% info$L1) %>% pull(ReturnVal)
  ret_l0 <- indiv_returns_period %>% filter(Stock %in% info$L0) %>% pull(ReturnVal)
  
  ihsg_start <- prices_period_stats$JKSE[1]
  ihsg_end   <- last(prices_period_stats$JKSE)
  ihsg_ret_pct <- ((ihsg_end / ihsg_start) - 1) * 100
  
  t_val <- NA
  p_val <- NA
  if(length(ret_l1) > 1 & length(ret_0) > 1) {
    t_res <- t.test(ret_l1, ret_l0, alternative = "greater")
    t_val <- round(as.numeric(t_res$statistic), 3)
    p_val <- round(t_res$p.value, 4)
  }
  
  stats_summary_final <- rbind(stats_summary_final, data.frame(
    Periode = period_name,
    Investable_Mean_Pct = round(mean(ret_l1, na.rm = TRUE) * 100, 2),
    Non_Invest_Mean_Pct = round(mean(ret_l0, na.rm = TRUE) * 100, 2),
    IHSG_Return_Pct = round(ihsg_ret_pct, 2),
    T_Value = t_val,
    P_Value = p_val
  ))
}

stats_summary_final <- stats_summary_final %>%
  mutate(Beat_Market = ifelse(Investable_Mean_Pct > IHSG_Return_Pct, "YES", "NO"))

cat("\n--- FINAL STANDARDIZED STATISTICAL TABLE (BASED ON PERIOD DEFINITIONS) ---\n")
print(stats_summary_final)


## ------------ PORTFOLIO SIMULATION FOR ALL PERIOD ------------
periods_data <- list(
  "2024-Q2" = list(start = "2024-04-01", end = "2024-06-30",
                   L1 = c("ANTM", "AVIA", "DSNG", "EMTK", "INCO", "KLBF", "MTEL", "PGEO", "SIDO", "UNVR"),
                   L0 = c("ASII", "AUTO", "BBCA", "BBNI", "BBRI", "BBTN", "BMRI", "ICBP", "INDF", "INTP", "JSMR", "SMGR", "SMSM", "SSMS", "UNTR")),
  "2024-Q3" = list(start = "2024-07-01", end = "2024-09-30",
                   L1 = c("ANTM", "ASII", "AUTO", "BBCA", "BBNI", "BBRI", "BBTN", "BMRI", "EMTK", "ICBP", "INDF", "INTP", "JSMR", "SMGR", "UNTR"),
                   L0 = c("AVIA", "DSNG", "INCO", "KLBF", "MTEL", "PGEO", "SIDO", "SMSM", "SSMS", "UNVR")),
  "2024-Q4" = list(start = "2024-10-01", end = "2024-12-31",
                   L1 = c("ANTM", "ASII", "AUTO", "DSNG", "EMTK", "INCO", "INDF", "INTP", "JSMR", "KLBF", "MTEL", "PGEO", "SMGR", "SSMS"),
                   L0 = c("AVIA", "BBCA", "BBNI", "BBRI", "BBTN", "BMRI", "ICBP", "SIDO", "SMSM", "UNTR", "UNVR")),
  "2025-Q1" = list(start = "2025-01-01", end = "2025-03-31",
                   L1 = c("ANTM", "ASII", "AUTO", "AVIA", "DSNG", "EMTK", "INCO", "KLBF", "MTEL", "PGEO", "SMGR", "SMSM", "SSMS"),
                   L0 = c("BBCA", "BBNI", "BBRI", "BBTN", "BMRI", "ICBP", "INDF", "INTP", "JSMR", "SIDO", "UNTR", "UNVR")),
  "2025-Q2" = list(start = "2025-04-01", end = "2025-06-30",
                   L1 = c("ASII", "AUTO", "AVIA", "BBTN", "DSNG", "INCO", "INTP", "JSMR", "KLBF", "MTEL", "PGEO", "SIDO", "SMGR", "SMSM", "UNVR"),
                   L0 = c("ANTM", "BBCA", "BBNI", "BBRI", "BMRI", "EMTK", "ICBP", "INDF", "SSMS", "UNTR")),
  "2025-Q3" = list(start = "2025-07-01", end = "2025-09-30",
                   L1 = c("SSMS", "UNTR", "ASII", "JSMR", "DSNG", "EMTK", "MTEL", "ICBP", "BBNI", "BBRI", "BMRI", "AUTO"),
                   L0 = c("BBCA", "SIDO", "INTP", "SMGR", "INDF", "AVIA", "SMSM", "INCO", "KLBF", "BBTN", "PGEO", "UNVR", "ANTM"))
)

simulate_period_logic <- function(price_data, stock_list, capital, type_name) {
  if (type_name == "IHSG Benchmark") {
    ihsg_start <- price_data$JKSE[1]
    growth <- price_data %>%
      mutate(PortfolioValue = capital * (JKSE / ihsg_start),
             Type = type_name) %>%
      select(Date, PortfolioValue, Type)
    return(growth)
  }
  
  stock_cols <- intersect(stock_list, colnames(price_data))
  if (length(stock_cols) == 0) return(NULL)
  
  subset_prices <- price_data[, c("Date", stock_cols)]
  price_start <- subset_prices[1, stock_cols, drop = FALSE]
  weights <- rep(1 / length(stock_cols), length(stock_cols))
  
  growth <- as.data.frame(subset_prices)
  growth$PortfolioValue <- NA
  
  for (i in 1:nrow(growth)) {
    price_change <- (as.numeric(growth[i, stock_cols]) / as.numeric(price_start)) - 1
    growth$PortfolioValue[i] <- capital * (1 + sum(weights * price_change, na.rm = TRUE))
  }
  
  growth$Type <- type_name
  return(growth[, c("Date", "PortfolioValue", "Type")])
}

all_portfolios_history <- data.frame()
periodic_stats_summary <- data.frame()

cap_l1 <- 100000000
cap_l0 <- 100000000
cap_ihsg <- 100000000

for (period_name in names(periods_data)) {
  info <- periods_data[[period_name]]
  
  prices_period <- data_close %>%
    filter(Date >= as.Date(info$start) & Date <= as.Date(info$end))
  
  if(nrow(prices_period) == 0) next
  
  sim_l1   <- simulate_period_logic(prices_period, info$L1, cap_l1, "Label 1 (Investable)")
  sim_l0   <- simulate_period_logic(prices_period, info$L0, cap_l0, "Label 0 (Non-investable)")
  sim_ihsg <- simulate_period_logic(prices_period, "JKSE", cap_ihsg, "IHSG Benchmark")
  
  ret_l1   <- (last(sim_l1$PortfolioValue) / cap_l1 - 1) * 100
  ret_l0   <- (last(sim_l0$PortfolioValue) / cap_l0 - 1) * 100
  ret_ihsg <- (last(sim_ihsg$PortfolioValue) / cap_ihsg - 1) * 100
  
  periodic_stats_summary <- rbind(periodic_stats_summary, data.frame(
    Periode = period_name,
    Return_L1_Pct = round(ret_l1, 2),
    Return_L0_Pct = round(ret_l0, 2),
    Return_IHSG_Pct = round(ret_ihsg, 2),
    Alpha_vs_IHSG = round(ret_l1 - ret_ihsg, 2)
  ))
  
  all_portfolios_history <- bind_rows(all_portfolios_history, sim_l1, sim_l0, sim_ihsg)
  
  cap_l1   <- last(sim_l1$PortfolioValue)
  cap_l0   <- last(sim_l0$PortfolioValue)
  cap_ihsg <- last(sim_ihsg$PortfolioValue)
}

quarter_info <- data.frame(
  Periode_Raw = names(periods_data),
  Start = as.Date(sapply(periods_data, function(x) x$start)),
  End = as.Date(sapply(periods_data, function(x) x$end))
) %>%
  mutate(
    Periode_Clean = paste0(substr(Periode_Raw, 6, 7), " ", substr(Periode_Raw, 1, 4)),
    MidDate = Start + (End - Start) / 2
  )

all_breaks <- c(quarter_info$Start, max(quarter_info$End))

cat("\n--- RINGKASAN STATISTIK RETURN PER PERIODE (SUMBER: data_close) ---\n")
print(periodic_stats_summary)

ggplot(all_portfolios_history, aes(x = Date, y = PortfolioValue, color = Type)) +
  geom_vline(xintercept = all_breaks, linetype = "dashed", color = "grey70", alpha = 0.8) +
  geom_text(data = quarter_info, aes(x = MidDate, y = -Inf, label = Periode_Clean), 
            inherit.aes = FALSE, vjust = 4, size = 3, fontface = "bold", color = "black") +
  geom_line(linewidth = 1.1) +
  scale_x_date(breaks = all_breaks, date_labels = "%d %b %y") +
  
  scale_y_continuous(labels = scales::label_number(
    prefix = "Rp ", big.mark = ".", decimal.mark = ","
  )) +
  scale_color_manual(values = c("Label 1 (Investable)" = "#2E8B57", 
                                "Label 0 (Non-investable)" = "#CD2626", 
                                "IHSG Benchmark" = "#0000FF")) +
  
  coord_cartesian(clip = "off") + 
  labs(title = "Continuous Portfolio Simulation (Q2 2024 - Q3 2025)",
       subtitle = "Equal-weight portfolios with initial capital of Rp100,000,000",
       x = "", y = "Portfolio Value",
       color = "Portfolio Strategy") +
  theme_minimal() +
  theme(
    legend.position = "top",
    plot.title = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    plot.margin = margin(t = 10, r = 10, b = 40, l = 10), 
    axis.text.x = element_text(angle = 0, size = 8), 
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank()
  )
