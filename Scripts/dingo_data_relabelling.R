
df <- fread("D:/LabelledDataSets/Kimber_Dingo/Dingo data/Combined Dingo Data.csv")
df$Time <- as.POSIXct(df$Time, format = "%Y/%m/%d %H:%M:%OS", tz = "UTC")

# I have to reduce the number of classes
df <- df %>%
  dplyr::mutate(
    Activity = dplyr::if_else(
      Activity %in% c(
        "Caching", "Carrying food", "Defecating", "Head-tail shake",
        "Playing", "Pouncing", "Raised leg urination", "Rolling",
        "Squatting urination", "Submissive roll", "Self-grooming",
        "Running", "Howling", "Digging", "Drinking", "Jumping"
      ),
      "Other",
      Activity
    )) %>%
    dplyr::mutate(
      Activity = dplyr::if_else(
        Activity %in% c(
          "Masticating Chewing", "Masticating Tearing"
        ),
        "Eating",
        Activity
      ))
# see the classes
class_counts <- df %>% dplyr::count(ID, Activity) %>% mutate(mins = (n/16)/60)
ggplot(class_counts, aes(x = Activity, y = mins, fill = as.factor(ID))) +
  geom_col(position = "stack") +
  labs(x = NULL, y = "Mins", fill = "ID") +
  my_theme() + 
  scale_fill_manual(values = more_colours)+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

fwrite(df, file.path("Data", species, "Formatted_raw_data.csv"))
