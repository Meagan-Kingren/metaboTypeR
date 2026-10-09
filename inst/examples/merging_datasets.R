#-------------------------------------------
#Script for Promethion Data in Paper
#-------------------------------------------


#-------------------------------------------
#Import data
#-------------------------------------------

run1 <- read.csv("run1_TS.csv", header = TRUE)
run2 <- read.csv("run2_TS.csv", header = TRUE)
run3 <- read.csv("run3_TS.csv", header = TRUE)
run4 <- read.csv("run4_TS.csv", header = TRUE)
run6 <- read.csv("run6_TS.csv", header = TRUE)


#Run 5 has a special case because the macro ran weird
run5 <- read_csv("run5_macro.csv")
run1_template <- read_csv("run1_TS.csv", n_max = 1)
target_cols <- names(run1_template)
run5_long <- run5 %>%
  pivot_longer(
    cols = -DateTime,
    names_to = c("Variable", "Animal"),
    names_pattern = "^(.*)_([0-9]+)$",
    values_to = "Value"
  )
run5_TS <- run5_long %>%
  pivot_wider(
    id_cols = c(DateTime, Animal),
    names_from = Variable,
    values_from = Value
  )
run5_TS <- run5_TS %>%
  rename(
    VO2_M = VO2,
    VCO2_M = VCO2,
    VH2O_M = VH2O,
    RER_M = RER,
    kcal_hr_M = kcal_hr,
    FoodInA_M = FoodInA,
    WaterInA_M = WaterInA,
    BodyMass_Mnz = BodyMass,
    PedSpeed_Mnz = PedSpeed,
    PedMeters_M = PedMeters,
    PedMeters_R = PedMeters_R,
    AllMeters_M = AllMeters,
    AllMeters_R = AllMeters_R,
    XBreak_R = Xbreak,
    YBreak_R = Ybreak,
    ZBreak_R = Zbreak,
    Still_pct_M = Still_pct,
    Sleep_pct_M = Sleep_pct
  )
missing_cols <- setdiff(target_cols, names(run5_TS))

for (col in missing_cols) {
  run5_TS[[col]] <- NA
}
run5_TS <- run5_TS %>%
  select(any_of(target_cols))
run5_TS <- run5_TS[, target_cols]
write_csv(run5_TS, "run5_TS_matched.csv")

#Now we need to rename run5 back to the cage format
animal_map <- c(
  "3610" = "5_1",
  "3601" = "5_2",
  "3593" = "5_3",
  "3609" = "5_4",
  "3619" = "5_5",
  "3594" = "5_6",
  "3604" = "5_7",
  "3597" = "5_8",
  "3612" = "5_9",
  "3615" = "5_10",
  "3617" = "5_11",
  "3622" = "5_12",
  "3599" = "5_13",
  "3616" = "5_14",
  "3600" = "5_15",
  "3608" = "5_16"
)

run5_TS$Animal <- animal_map[as.character(run5_TS$Animal)]

run5 <- run5_TS %>%
  filter(Animal != "NA")

#-------------------------------------------
#Now it's time to align to proper times
#-------------------------------------------

#First we must make sure DateTime reads as a time and force it to be the correct timezone

run1 <- run1 %>%
  mutate(DateTime = mdy_hm(DateTime, tz = "America/Chicago"))

attr(run1$DateTime, "tzone")   # should now print "America/Chicago"


run2 <- run2 %>%
  mutate(DateTime = ymd_hms(DateTime, tz = "America/Chicago"))

sum(is.na(run2$DateTime))   # should be 0 if every row matches this format

attr(run2$DateTime, "tzone")   # should now print "America/Chicago"


run3 <- run3 %>%
  mutate(DateTime = mdy_hm(DateTime, tz = "America/Chicago"))

attr(run3$DateTime, "tzone")   # should now print "America/Chicago"


run4 <- run4 %>%
  mutate(DateTime = mdy_hm(DateTime, tz = "America/Chicago"))

attr(run4$DateTime, "tzone")   # should now print "America/Chicago"


run5 <- run5 %>%
  mutate(DateTime = mdy_hm(DateTime, tz = "America/Chicago"))

attr(run5$DateTime, "tzone")   # should now print "America/Chicago"

run6 <- run6 %>%
  mutate(DateTime = mdy_hm(DateTime, tz = "America/Chicago"))

attr(run6$DateTime, "tzone")   # should now print "America/Chicago"


#Next we need to set the cutoffs (so this is the morning of injury!)
cutoff_data1 <- as.POSIXct("2023-06-27 07:30:00", format = "%Y-%m-%d %H:%M:%S", #change to proper YYYY-MM-DD date for each df
                           tz = "America/Chicago")
cutoff_data2 <- as.POSIXct("2023-06-29 07:28:49", format = "%Y-%m-%d %H:%M:%S", #change to proper YYYY-MM-DD date for each df
                           tz = "America/Chicago")
cutoff_data3 <- as.POSIXct("2023-08-01 07:05:28", format = "%Y-%m-%d %H:%M:%S", #change to proper YYYY-MM-DD date for each df
                           tz = "America/Chicago")
cutoff_data4 <- as.POSIXct("2023-08-03 07:50:35", format = "%Y-%m-%d %H:%M:%S", #change to proper YYYY-MM-DD date for each df
                           tz = "America/Chicago")
cutoff_data5 <- as.POSIXct("2023-09-13 07:50:35", format = "%Y-%m-%d %H:%M:%S", #change to proper YYYY-MM-DD date for each df
                           tz = "America/Chicago")
cutoff_data6 <- as.POSIXct("2023-09-14 07:15:00", format = "%Y-%m-%d %H:%M:%S", #change to proper YYYY-MM-DD date for each df
                           tz = "America/Chicago")

#Now we can filter the data to the cutoffs for each run!
data1_filt <- run1 %>%
  filter(DateTime >= cutoff_data1) %>%
  group_by(DateTime) %>%
  arrange(DateTime, .by_group = TRUE) %>%
  mutate(hour = as.numeric(difftime(DateTime,
                                    first(DateTime),
                                    units = "hours"))) %>%
  ungroup()


data2_filt <- run2 %>%
  filter(DateTime >= cutoff_data2) %>%
  group_by(DateTime) %>%
  arrange(DateTime, .by_group = TRUE) %>%
  mutate(hour = as.numeric(difftime(DateTime,
                                    first(DateTime),
                                    units = "hours"))) %>%
  ungroup()


data3_filt <- run3 %>%
  filter(DateTime >= cutoff_data3) %>%
  group_by(DateTime) %>%
  arrange(DateTime, .by_group = TRUE) %>%
  mutate(hour = as.numeric(difftime(DateTime,
                                    first(DateTime),
                                    units = "hours"))) %>%
  ungroup()


data4_filt <- run4 %>%
  filter(DateTime >= cutoff_data4) %>%
  group_by(DateTime) %>%
  arrange(DateTime, .by_group = TRUE) %>%
  mutate(hour = as.numeric(difftime(DateTime,
                                    first(DateTime),
                                    units = "hours"))) %>%
  ungroup()


data5_filt <- run5 %>%
  filter(DateTime >= cutoff_data5) %>%
  group_by(DateTime) %>%
  arrange(DateTime, .by_group = TRUE) %>%
  mutate(hour = as.numeric(difftime(DateTime,
                                    first(DateTime),
                                    units = "hours"))) %>%
  ungroup()


data6_filt <- run6 %>%
  filter(DateTime >= cutoff_data6) %>%
  group_by(DateTime) %>%
  arrange(DateTime, .by_group = TRUE) %>%
  mutate(hour = as.numeric(difftime(DateTime,
                                    first(DateTime),
                                    units = "hours"))) %>%
  ungroup()


#-----------------------------------------------
#Now we need to merge the datasets together
#-----------------------------------------------
merged_df <- rbind(data1_filt, data2_filt, data3_filt, data4_filt, data5_filt, data6_filt)


#now to group the data together with the metadata
group <- read.csv("groups.csv", header = TRUE)
merged_df <- merge(merged_df, group, by = "Animal")

#so our dataset has an extra empty cage that we need to remove
merged_df <- merged_df %>%
  filter(subject.id != "NA")

#-----------------------------------------------
#Now we want to create a new hour countup so we can compare the same hour across multliple dates
#-----------------------------------------------

#now we add in the new hour count to make sure we can filter and align by experimental hour
##this is key because runs started on different days! in using this method, we are able to compare effectively

df1 <- merged_df %>%
  group_by(subject.id) %>%
  arrange(DateTime, .by_group = TRUE) %>%
  mutate(first_day = as.Date(first(DateTime))) %>%   # record each subject's first calendar day
  filter(
    as.Date(DateTime) > first_day |                  # keep all rows after the first day
      (as.Date(DateTime) == first_day &                # OR on the first day...
         hour(DateTime) >= 7)                            # ...only keep rows at/after 7am (or whatever your first light cycle is)
  ) %>%
  mutate(exp.hour = as.numeric(difftime(DateTime,
                                        first(DateTime),
                                        units = "hours"))) %>%
  ungroup() %>%
  select(-first_day)                                     # drop helper column


#now we need to add more filter data (hours and days_)
df1 <- df1 %>%
  mutate(exp.day = floor(exp.hour / 24) +1) %>%
  mutate(exp.min = exp.hour*60)


#-----------------------------------
#Now let's write a CSV file to save this stage of merged data before we start experiment specific analyses
#-----------------------------------
write_csv(df1, "all_runs_merged.csv")

