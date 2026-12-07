library(dplyr)
library(WaveletComp)
source("../script/script_data.R")

data_filter <- data_final %>%
  filter(year < 1796) %>%
  mutate(
    sqsm=sqrt(smpx)
  )

aa <- analyze.wavelet(data_filter, "sqsm",
                dt=1/52,
                upperPeriod = 16,
                lowerPeriod = 1/8,
                loess.span = 0.9,
                make.pval = FALSE)

obsperiod <- lapply(1:nrow(data_filter), function(x) {
  data.frame(
    year=data_filter$year[x],
    week=data_filter$week[x],
    period=sum(aa$Period*aa$Power[,x])/sum(aa$Power[,x])
  )
}) %>%
  bind_rows

plot(pp)
