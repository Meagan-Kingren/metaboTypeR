#------------------------------------------------------------------------------
#Load data in and filter out burned animals from shams
#------------------------------------------------------------------------------

merged_df <- read.csv("all_runs_merged.csv", header = TRUE)
sham_df <- merged_df %>%
  filter(!injury %in% c("SB", "LB"))

sham_TS <- sham_df

circadian <- read.csv("hyperburn_circadian.csv", header = TRUE)
sham_circadian <- circadian %>%
  filter(!Burn.Size %in% c("1", "2"))

#------------------------------------------------------------------------------
#before we do anything, we need to fix the TS time inputs bc they got messed up
#------------------------------------------------------------------------------

sham_TS <- sham_TS %>%
  mutate(
    DateTime = ymd_hms(DateTime, tz = "UTC"),
    DateTime = with_tz(DateTime, "America/Chicago")
  )

head(sham_TS$DateTime)

#------------------------------------------------------------------------------
#Now we can start trying to wrangle this data togehter as TS + circadian and align it
#------------------------------------------------------------------------------

#create light cycle period for the TS data
sham_TS <- sham_TS %>%
  mutate(
    Cycle = if_else(hour(DateTime) >= 7 & hour(DateTime) < 19, 1, 0),
    LightDark = factor(
      if_else(hour(DateTime) >= 7 & hour(DateTime) < 19, "Light", "Dark"),
      levels = c("Light", "Dark")
    )
  )

#to make merging easier
sham_circadian <- sham_circadian %>%
  rename(subject.id = Animal)

#verify common names
names(sham_TS)
names(sham_circadian)

#so here, we see that sham_TS has "exp.day" and sham_circadian has "Day"
sham_circadian <- sham_circadian %>%
  rename(exp.day = Day)

#it also automatically adds a 0.5 for the light cycle period for a day
sham_circadian <- sham_circadian %>%
  mutate(exp.day = floor(exp.day))

#merge using
sham_merged <- sham_TS %>%
  left_join(
    sham_circadian,
    by = c("subject.id", "exp.day", "Cycle")
  )

#let's trim out extra columns we do not want
cat(names(sham_merged), sep = "\n")

library(dplyr)

sham_merged_subset <- sham_merged %>%
  select(
    Animal,
    DateTime,
    VO2_M,
    VCO2_M,
    VH2O_M,
    kcal_hr_M,
    RER_M,
    FoodInA_M,
    WaterInA_M,
    BodyMass_Mnz,
    PedSpeed_Mnz,
    PedMeters_M,
    PedMeters_R,
    AllMeters_M,
    AllMeters_R,
    Still_pct_M,
    Sleep_pct_M,
    subject.id,
    group,
    injury,
    housing_temp,
    sex,
    body.mass,
    body.temp,
    heart.mass,
    liver.mass,
    kidney.mass,
    spleen.mass,
    BAT.mass,
    iWAT.mass,
    gWAT.mass,
    exp.hour,
    exp.day,
    exp.min,
    Cycle,
    LightDark,
    Avg_EE,
    Tot_EE,
    Avg_VO2,
    Avg_VCO2,
    Avg_RER,
    Avg_VH2O,
    R_EE_30,
    R_RER_30,
    QR_EE_30,
    QR_RER_30,
    Rdur_hrs,
    A_EE_15,
    A_RER_15,
    QA_EE_15,
    QA_RER_15,
    Adur_hrs,
    UptakeA_g,
    UptakeA_N,
    UptakeA_Sum,
    UptakeA_min,
    InterUptakeA_min,
    UptakeWA_g,
    UptakeWA_N,
    UptakeWA_Sum,
    UptakeWA_min,
    InterUptakeWA_min,
    Walk_pct,
    Still_pct,
    Sleep_pct,
    Sleep_hrs
  )

#Go ahead and write a csv file to make sure we save this combined format! H
write.csv(sham_merged_subset, "sham_TS_circadian_merged.csv")

#------------------------------------------------------------------------------
#Now it is time to filter some data that is out of the realm of physiological possiblity
#------------------------------------------------------------------------------

#RER is between 0.6 and 1.2 always
sham_merged_subset <- sham_merged_subset %>%
  mutate(
    RER_M = ifelse(RER_M < 0.6 | RER_M > 1.2, NA, RER_M)
  )

#FOOD
##first, we have to reset the timescale so mice start at 0g and don't include earlier food input data than our timescale
##Mice eat roughly ~3-5g per day. If we say they only eat in the dark period, which is 12h, that means we should filter data more than 0.4g per hourly event... we will filter out events more than 1g to be safe
sham_merged_subset <- sham_merged_subset %>%
  arrange(subject.id, DateTime) %>%
  group_by(subject.id) %>%
  mutate(
    FoodInA_reset = FoodInA_M - first(FoodInA_M)
  ) %>%
  ungroup()

##then create feeding events to filter out the larger food caching events (where they just removed food from hopper but didn't eat it)
sham_merged_subset <- sham_merged_subset %>%
arrange(subject.id, DateTime) %>%
  group_by(subject.id) %>%
  mutate(
    feeding_event = FoodInA_reset -
      lag(FoodInA_reset, default = first(FoodInA_reset))
  ) %>%
  ungroup()

##Now we can exclude food caching events
sham_merged_subset <- sham_merged_subset %>%
  mutate(
    feeding_event = ifelse(
      feeding_event > 1,
      NA,
      feeding_event
    )
  )


##And then we need to create the corrected cumulative food intake column
sham_merged_subset <- sham_merged_subset %>%
  group_by(subject.id) %>%
  mutate(
    FoodInA_QC = cumsum(replace_na(feeding_event, 0))
  ) %>%
  ungroup()


#BODY MASS
##Sometimes mice carry food into the hopper
##Let's filter out such events and hours where the mice did not go into their body mass hoppers

sham_merged_subset <- sham_merged_subset %>%
  arrange(subject.id, DateTime) %>%
  group_by(subject.id) %>%
  mutate(
    local_median = rollapply(
      BodyMass_Mnz,
      width = 3,
      FUN = median,
      fill = NA,
      align = "center",
      na.rm = TRUE
    ),

    BodyMass_Mnz_QC = case_when(
      BodyMass_Mnz == 0 ~ NA_real_,
      BodyMass_Mnz > 50 ~ NA_real_,
      !is.na(local_median) &
        abs(BodyMass_Mnz - local_median) / local_median > 0.05 ~ NA_real_,
      TRUE ~ BodyMass_Mnz
    )
  ) %>%
  ungroup() %>%
  select(-local_median)

###PedMeters + AllMeters + WaterIn
#mice can only ambulate about the cage a few hundred meters per day (no wheels), so we will filter out days that total more than 1000m
## we could also take the same approach as spreading this out over 12h and saying hours with more than 100m should be filtered out as artifact data
###Regardless, all of these need to restart their summing because we trimmed time off the front of each dataset

#AND

#Filter based on biologically relevant values
##Water intake is ~3-5g per day
##All meters we will do a bit larger range than PedMeters
sham_merged_subset <- sham_merged_subset %>%
  arrange(subject.id, DateTime) %>%
  group_by(subject.id) %>%

  # First calculate resets and events
  mutate(

    # Water
    WaterInA_reset = WaterInA_M - first(WaterInA_M),
    WaterInA_event = WaterInA_reset -
      lag(WaterInA_reset, default = first(WaterInA_reset)),

    # Pedestrian meters
    PedMeters_reset = PedMeters_M - first(PedMeters_M),
    PedMeters_event = PedMeters_reset -
      lag(PedMeters_reset, default = first(PedMeters_reset)),

    # Total meters
    AllMeters_reset = AllMeters_M - first(AllMeters_M),
    AllMeters_event = AllMeters_reset -
      lag(AllMeters_reset, default = first(AllMeters_reset))
  ) %>%

  # QC filter events BEFORE cumulative sums
  mutate(

    WaterInA_event = ifelse(
      WaterInA_event < 0 | WaterInA_event > 1,
      NA,
      WaterInA_event
    ),

    PedMeters_event = ifelse(
      PedMeters_event < 0.1,
      NA,
      PedMeters_event
    ),

    AllMeters_event = ifelse(
      AllMeters_event < 0.15,
      NA,
      AllMeters_event
    ),

    # Recalculate cumulative totals using filtered events
    WaterInA_QC = cumsum(replace_na(WaterInA_event, 0)),
    PedMeters_QC = cumsum(replace_na(PedMeters_event, 0)),
    AllMeters_QC = cumsum(replace_na(AllMeters_event, 0))
  ) %>%

  ungroup()

#TIME
##Now we want to limit to just the first 14d of experiment.
##Animals get pulled for DEXA scans at light cycle start prior to sacrifice
#So now we need to add a rough hour endpoint for each animal
sham_merged_subset <- sham_merged_subset %>%
  filter(exp.hour <= 312)


#Finally,let's write this as a CSV file
write.csv(sham_merged_subset, "14d_sham_data.csv")


