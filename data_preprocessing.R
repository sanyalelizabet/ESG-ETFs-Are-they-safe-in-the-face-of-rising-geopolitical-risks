#' Winsorize a vector by trimming extreme values
#'
#' @param vector The input vector to be winsorized
#' @param trim_fraction The fraction of extreme values to be trimmed from both ends
#'
#' @return The winsorized vector
winsorize <- function(vector, trim_fraction) {
  vector <- replace(
    vector,
    vector > quantile(vector, 1 - trim_fraction , na.rm=TRUE),
    quantile(vector, 1 - trim_fraction, na.rm=TRUE)
  )
  vector <- replace(
    vector,
    vector < quantile(vector, trim_fraction, na.rm=TRUE),
    quantile(vector, trim_fraction, na.rm=TRUE)
  )
  return(vector)
}



GPR_daily <- read_delim("Data/GPR_daily.csv", 
                        delim = ";", 
                        escape_double = FALSE, 
                        trim_ws = TRUE) %>% 
  mutate(Date = as.Date(as.character(Date), format = "%Y%m%d"))
save(GPR_daily, file="GPR_daily.Rdata")
GPR_monthly <- read_delim("Data/gpr_monthly.csv", 
                          delim = ";", 
                          escape_double = FALSE, 
                          trim_ws = TRUE) %>% 
  mutate(date = as.Date(as.character(month),format = "%d.%m.%Y"),
         date = ceiling_date(date, unit = "month") - days(1))

VXEFA_History <- read_csv("Data/VXEFA_History.csv") %>% 
  mutate(date = as.Date(DATE, format = "%m/%d/%Y")) %>% 
  mutate(VXEFA = CLOSE/100) %>% 
  mutate(delta_VXEFA = VXEFA/dplyr::lag(VXEFA)-1) %>% 
  dplyr::select(date, VXEFA, delta_VXEFA)

VIX_History <- read_csv("Data/VIX_History.csv") %>% 
  mutate(date = as.Date(DATE, format = "%m/%d/%Y")) %>% 
  mutate(VIX = CLOSE/100) %>% 
  mutate(delta_VIX = VIX/dplyr::lag(VIX)-1) %>% 
  dplyr::select(date, VIX, delta_VIX)

OVX_History <- read_csv("Data/OVX_History.csv") %>% 
  mutate(date = as.Date(DATE, format = "%m/%d/%Y")) %>% 
  mutate(OVX = OVX/100) %>% 
  mutate(delta_OVX = OVX/dplyr::lag(OVX)-1) %>% 
  dplyr::select(date, OVX, delta_OVX)


esg_mwd <- read_csv("Data/esg_mwd.csv", col_types = cols(time = col_date(format = "%Y-%m-%d")))
save(esg_mwd, file="esg_mwd.Rdata")

term_spread <- read_csv("Data/T10Y3M.csv")  %>% mutate(T10Y3M = as.numeric(T10Y3M))


data_price <- read_excel("Data/prices_close.xlsx")

data <- read_delim("Data/total_return_green_etfs.csv", delim = ";", escape_double = FALSE, trim_ws = TRUE) %>%
  dplyr::select(date, where(is.numeric)) %>% 
  pivot_longer(-date, names_to = "ISIN", values_to = "price") %>% mutate(date =as.Date(date, "%d.%m.%Y"))


data_monthly <- data  %>%
  group_by(ISIN) %>%
  arrange(date) %>%
  drop_na() %>% 
  tq_transmute(select = price,
               mutate_fun = periodReturn,
               period='monthly',
               type = "arithmetic",
               col_rename = "returns") %>% 
  mutate(date = ceiling_date(date, unit = "month") - days(1) ) %>% 
  ungroup()  %>% 
  mutate(returns = winsorize(returns, 0.0007)
  ) %>% 
  left_join(GPR_monthly %>% dplyr::select(date, GPR,GPRT,GPRA , GPRC_RUS, GPRC_CHN, GPRC_USA, GPRC_ISR ) %>% drop_na()  ) %>%  
  left_join(factor_mom_monthly)   %>%  left_join(factors_five_monthly)

data_monthly_price <- data_price  %>%
  group_by(ISIN) %>%
  arrange(date) %>%
  drop_na() %>% 
  tq_transmute(select = price,
               mutate_fun = periodReturn,
               period='monthly',
               type = "arithmetic",
               col_rename = "returns_price") %>% 
  mutate(date = ceiling_date(date, unit = "month") - days(1) ) %>% 
  ungroup()  %>% 
  mutate(returns_price = winsorize(returns_price, 0.0007)
  )  
save(data_monthly_price, file="data_monthly_price")
data_price <- data_price %>% 
  group_by(ISIN) %>% 
  arrange(ISIN, date) %>% 
  mutate(price = ifelse(is.na(price), dplyr::lag(price), price))%>%
  drop_na() %>% 
  tq_transmute(select = price,
               mutate_fun = periodReturn,
               period='daily',
               type = "log",
               col_rename = "returns") %>% 
  ungroup() %>% 
  mutate(returns=winsorize(returns, 0.00001)
  ) %>% 
  drop_na() 


data <- data %>% 
  group_by(ISIN) %>% 
  arrange(ISIN, date) %>% 
    tq_transmute(select = price,
               mutate_fun = periodReturn,
               period='daily',
               type = "log",
               col_rename = "returns") %>% 
  ungroup() %>% 
  mutate(returns=winsorize(returns, 0.00001)
  ) %>% 
  drop_na() %>% 
  left_join(GPR_daily, by = c("date" = "Date")) %>% 
  drop_na() %>% 
  left_join(VIX_History) %>% 
  left_join(OVX_History) %>% 
  left_join(esg_mwd, by=c("date"="time")) %>% 
  replace_na(list(delta_VIX = 0, delta_OVX = 0, returns = 0)) %>% unique()

data_price <- data_price %>% 
  left_join(GPR_daily, by = c("date" = "Date")) %>% 
  drop_na() %>% 
  left_join(VIX_History) %>% 
  left_join(OVX_History) %>% 
  left_join(esg_mwd, by=c("date"="time")) %>% 
  replace_na(list(delta_VIX = 0, delta_OVX = 0, returns = 0)) %>% unique()
save(data_price, file="data_price.Rdata")

process_factors <- function(data, date_format = "daily") {
  if (date_format == "monthly") {
    data$date <-  paste0(as.character(data$date), "01")
    
  } 
  # Convert date column to Date format
  data$date <- as.Date(as.character(data$date), format = "%Y%m%d")
  
  # Divide all columns except the date column by 100
  data[, -1] <- data[, -1] / 100
  
  return(data)
}

# Read and process monthly factors
factor_mom_monthly <- read_csv("Data/Developed_MOM_Factor.csv") 
colnames(factor_mom_monthly) <- c("date", "WML")
factor_mom_monthly <- process_factors(factor_mom_monthly, "monthly")
factor_mom_monthly$date <- ceiling_date(factor_mom_monthly$date, unit = "month") - days(1)

factors_five_monthly <- read_csv("Data/Developed_5_Factors.csv") 
colnames(factors_five_monthly) <-  c("date", "Mkt.RF", "SMB", "HML","RMW", "CMA", "RF")
factors_five_monthly <- process_factors(factors_five_monthly, "monthly")
factors_five_monthly$date <- ceiling_date(factors_five_monthly$date, unit = "month") - days(1)
# Read and process daily factors
factor_mom_daily <- read_delim("Data/Developed_MOM_Factor_Daily.csv" , 
                             delim = ";", escape_double = FALSE, trim_ws = TRUE) 
colnames(factor_mom_daily) <- c("date", "WML")
factor_mom_daily <- process_factors(factor_mom_daily)

factors_five_daily <- read_delim("Data/Developed_5_Factors_Daily.csv", 
                                 delim = ";", escape_double = FALSE, trim_ws = TRUE)
colnames(factors_five_daily) <- c("date", "Mkt.RF", "SMB", "HML","RMW", "CMA", "RF")
factors_five_daily <- process_factors(factors_five_daily)

global_factors <- read_excel("Data/global_factors.xlsx") %>% 
  pivot_wider(id_cols=date, 
              names_from = name,
              values_from = c(ret)) %>% dplyr::select(date,
                                               Mkt.RF = market_equity,
                                               SMB = size, 
                                               HML = value, 
                                               WML=momentum)

data <- data %>%
  mutate(
    delta_VIX = coalesce(delta_VIX, 0),
    delta_OVX = coalesce(delta_OVX, 0),
    returns = coalesce(returns, 0)
  ) %>% left_join(factor_mom_daily) %>% left_join(factors_five_daily) %>% left_join(term_spread)

save(data, file="data.Rdata")

fund_flows<- read_delim("Data/total_net_assets.csv", 
                         delim = ";", escape_double = FALSE, trim_ws = TRUE)
fund_flows$date <- as.Date(fund_flows$date, format = "%d.%m.%Y")


data_monthly <- data_monthly  %>% 
  mutate(date = as.Date(date)) %>% 
  left_join(GPR_monthly %>% dplyr::select(date, GPR, GPRT, GPRA , GPRC_RUS, GPRC_CHN, GPRC_USA, GPRC_ISR ) %>% drop_na()  ) %>%  
  left_join(factor_mom_monthly)   %>%  left_join(factors_five_monthly) #%>% 
 # left_join(fund_flows)%>% group_by(ISIN) %>% arrange(date) %>% 
 # mutate(lag_ret = lag(returns), lag_tna = lag(TNA),  tna_change = (TNA - lag_tna * (1 + lag_ret)) / lag_tna) %>% ungroup()

save(data_monthly, file="data_monthly.Rdata")