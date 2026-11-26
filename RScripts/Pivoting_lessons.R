library(tidyr)

#old fashioned way to format widedata into longdata
very_longdata <-
  pivot_longer(
    data = widedata,
    cols      = -ID,
    names_to  = "variable",
    values_to = "value"
  )

intermediate_longdata <-
  separate(
    data = very_longdata,
    col = variable,
    into = c("trait", "visit"),
    sep = "_")

longdata_2 <-
  pivot_wider(
    data = intermediate_longdata,
    names_from = trait,
    values_from = value)

#one-step way to format widedata into longdata, only possible when column names are built consistently
longdata_3 <-
  pivot_longer(
    data = widedata,
    cols  = contains("trait"),
    names_to  = c(".value", "Visit"),
    names_sep = "_"
  )

#format longdata into widedata
#trait1-3 clustered in neighbouring columns
widedata_2 <-
pivot_wider(
  data = longdata,
  names_from   = Visit,
  values_from  = starts_with("trait"),
  names_vary   = "slowest"
)

#bl & fu clustered in neighbouring columns for every trait
widedata_3 <-
  pivot_wider(
    data = longdata,
    names_from   = Visit,
    values_from  = starts_with("trait"),
    names_vary   = "fastest"
  )