dv_app_event_all_qtr
library(ggplot2)
library(tsibble)
library(fpp3)

dv_app_event_all_year %>% ggplot(aes(x = Year, y = `Applications made`)) +                                       
  geom_line(linewidth=0.9, linetype="solid")

#tsibble::tibble(dv_app_event_all_year, index = Year)

dv_ts_qr <- dv_app_event_all_qtr %>% ungroup() %>% mutate(Qr = yearquarter(paste0(Year, " Q", Quarter))) %>% 
  as_tsibble(index = Qr) %>% select(Qr, Apps = `Applications made`)

dv_ts_graph <- dv_ts_qr %>% gg_subseries(Apps)