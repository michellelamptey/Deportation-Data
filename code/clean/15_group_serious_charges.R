stays |> count(msc_charge, sort = TRUE)

msc_groups <- list(
  "Immigration" = c(
    "Illegal Re-Entry (INA SEC.101(a)(43)(O), 8USC1326 only)",
    "Illegal Entry (INA SEC.101(a)(43)(O), 8USC1325 only)",
    "Smuggling Aliens", "False Citizenship",
    "Immigration (Possess of Fraud. Immigration Docs)"),
  "DUI / traffic" = c(
    "Driving Under Influence Liquor", "Driving Under Influence Drugs",
    "Traffic Offense", "Hit and Run"),
  "Drug" = c(
    "Amphetamine - Possession", "Amphetamine - Sell", "Cocaine - Possession",
    "Cocaine - Sell", "Cocaine - Smuggle", "Heroin - Sell", "Heroin - Smuggle",
    "Marijuana", "Marijuana - Possession", "Marijuana - Sell", "Marijuana - Smuggle",
    "Synthetic Narcotic - Possession", "Synthetic Narcotic - Sell",
    "Synthetic Narcotic - Smuggle", "Drug Possession", "Dangerous Drugs",
    "Drug Trafficking"),
  # UCR "violent crime": murder & non-negligent manslaughter, rape, robbery, aggravated assault
  "Violent" = c(
    "Aggravated Assault - Family-Strongarm",
    "Aggravated Assault - Gun", "Aggravated Assault - Non-family-Weapon",
    "Aggravated Assault - Weapon", "Robbery", "Robbery - Business-Gun",
    "Robbery - Street-Strongarm", "Homicide", "Homicide-Willful Kill-Gun",
    "Voluntary - Manslaughter"),
  "Sex crimes" = c(
    "Sex Assault", "Sex Offense", "Rape - Strongarm", "Rape - Remarks",
    "Statutory Rape - No Force", "Sex Offense Against Child-Fondling",
    "Lewd or Lascivious Acts with Minor",
    "Enticement of Minor for Indecent Purposes - via Telecommunications",
    "Sexual Exploitation of Minor - Prostitution",
    "Sexual Exploitation of Minor - Sex Performance",
    "Obscene Material", "Prostitution"),
  "Property / fraud" = c(
    "Burglary", "Larceny", "Vehicle Theft",
    "Unauthorized Use of Vehicle (includes joy riding)",
    "Possession Stolen Property", "Receive Stolen Property", "Trespassing",
    "Fraud", "Fraud By Wire", "Fraud - False Statement",
    "Forgery Of (identify in comments)"),
  "Public order / weapons / other" = c(
    "Weapon Offense", "Possession Of Weapon", "Carrying Prohibited Weapon",
    "Firing Weapon", "Resisting Officer", "Obstruct Police",
    "Flight To Avoid (prosecution, confinement, etc.)", "Failure To Appear",
    "Violation of a Court Order", "Evidence - Destroying", "Disorderly Conduct",
    "Public Order Crimes", "Liquor - Possession", "Smuggling",
    "Cruelty Toward Wife", "Cruelty Toward Child", "Domestic Violence",
    "Homicide-Negligent Manslaughter-Vehicle",   # negligent: not UCR violent crime
    "Assault", "Simple Assault", "Battery",      # simple assault: not UCR violent crime
    "Indecent Exposure")
)

add_msc_group <- function(df) {
  # keep only the charges that appear in this dataset (avoids fct_collapse's "unknown levels" warning)
  groups <- compact(map(msc_groups, \(x) intersect(x, unique(as.character(df$msc_charge)))))
  df |>
    mutate(
      msc_group = msc_charge |>
             as.character() |>
             fct_collapse(!!!groups, other_level = "Other") |>
             fct_na_value_to_level(level = "No conviction recorded") |>
             fct_infreq())
}

stays <- add_msc_group(stays)

# msc_group should refine conviction, not duplicate it:
# every "No conviction recorded" row should have conviction == "None"
stays |> count(msc_group, conviction)

bad <- filter(stays, msc_group == "No conviction recorded", conviction != "None")
nrow(bad)
if (nrow(bad) > 0) warning(nrow(bad), " stays have no MSC charge but a recorded conviction")

# confirm that i haven't just made these two variables collinear
table(stays$msc_group, stays$conviction)
