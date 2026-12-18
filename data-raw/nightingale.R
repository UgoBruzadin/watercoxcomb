# Monthly mortality rates (per 1,000 per annum) from Nightingale (1858),
# as transcribed in HistData::Nightingale.
if (requireNamespace("HistData", quietly = TRUE)) {
  src <- HistData::Nightingale
  nightingale <- data.frame(
    Date = src$Date, Month = as.character(src$Month), Year = src$Year,
    Disease.rate = src$Disease.rate, Wounds.rate = src$Wounds.rate,
    Other.rate = src$Other.rate
  )
  save(nightingale, file = "data/nightingale.rda", compress = "xz")
}
