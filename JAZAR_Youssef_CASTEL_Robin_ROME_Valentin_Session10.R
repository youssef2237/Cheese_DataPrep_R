#Session10
#Final Project

# Group members: Youssef JAZAR, Robin CASTEL, Valentin ROME


library(tidyverse)
library(readr)
library(readxl)

# First, we have to formate the 3rd sheet because two tables are in the same sheet. 
#We separate them in two different dataframes df1 and df2.

df1 <- read_xlsx("group010.xlsx", sheet = 3, n_max = 32)
df2 <- read_xlsx("group010.xlsx", sheet = 3, skip = 33)

# Now, we want to formate the columns name in order to merge them properly.
# We add clean names that merges informations in the first columns to not lose information. 

df1names <- c("Year","American_Cheddar","American_Other","American_Total","Italian_Provolone",
              "Italian_Romano","Italian_Parmesan","Italian_Mozzarella","Italian_Ricotta",
              "Italian_Other","Italian_Total","Misc_Swiss","Misc_Brick")

df1 <- read_xlsx("group010.xlsx", sheet = 3, col_names = df1names, n_max = 32, skip = 4)%>%
  select(-American_Total, -Italian_Total)%>%
  head(n = -5)

# We have deleted the totals to not complicate the calculs.

df2names <- c("Year", "Misc_Muenster", "Misc_Cream_Neufchatel", "Misc_Blue", "Misc_Other", 
              "Misc_Total", "All_cheese_Total", "Processed_Cheese", "Processed_Foods_Spreads", 
              "Processed_Total", "Cheese_content", "Consumed_as_natural")

df2 <- read_xlsx("group010.xlsx", sheet = 3, col_names = df2names, skip = 37)%>%
  select(-Misc_Total, -All_cheese_Total, -Processed_Total)%>%
  head(n = -9)

#Now, we have to merge the table usig bind_rows


merged_df1_df2 <- bind_cols(df1, df2)%>%
  select(-Year...12)


# We want to erase the empty rows (11 and 22).

merged_df1_df2 <- merged_df1_df2[-c(11,22), ]


glimpse(merged_df1_df2)

# Finally, we transform the df as numeric. We want everything to change except the "Year" column, and renaming it correctly.

merged_df1_df2 <- merged_df1_df2%>%
  mutate(across(-Year...1, as.numeric))%>%
  rename(Year = Year...1)
glimpse(merged_df1_df2)

clean3rdsheet <- merged_df1_df2

#Now, the 3rd sheet is tidy and ready. We move to the second sheet.

df3 <- read_xlsx("group010.xlsx", sheet = 2, skip = 2)

df3names <- c("Year", "American_Cheddar", "American_Other", "American_Total", 
              "Italian_Mozzarella", "Italian_Other", "Italian_Total", "Misc_Swiss", 
              "Misc_Blue", "Misc_Brick", "Misc_Muenster", "Misc_Cream_Neufchatel", 
              "Misc_Hispanic", "Misc_Other", "Total_Non_American", "Imported_not_cow", 
              "Total_natural_cheese", "Processed_Cheese", "Processed_Foods_Spreads", "Processed_Total")

df3 <- read_xlsx("group010.xlsx", col_names = df3names, sheet = 2, skip = 3)%>%
  head(n = -11)%>%
  select(-American_Total, -Italian_Total, -Total_Non_American, -Processed_Total, -Total_natural_cheese)

# Concerning the NAs, we can observe that the consumption has augmented between 1997 and 2010. SO, we can assume that the consumption is not 0.
# However, we don't want to impute them randomly or using the mean. So, we want are going to let them like this, to signify that we don't have the information.
# If we want to make some calculations, we would have to use na.rm to avoid errors.



# Now, we want to see if the columns are fitting in the previous table. We are preparly the merging

glimpse(clean3rdsheet)
glimpse(df3)

colnames(clean3rdsheet)
colnames(df3)


df3 <- df3%>%
  mutate(across(-Year, as.numeric))


#Now we can merge the two tables
# We have used bind_rows because it creates automatically the missing columns and the NA in it. Moreover, it was easier to deal with columns names than column positions. 
cleantable <- bind_rows(clean3rdsheet, df3)

colnames(cleantable)

cleantable <- cleantable %>%
  select(Year,
         American_Cheddar, American_Other,
         Italian_Mozzarella, Italian_Provolone, Italian_Ricotta, Italian_Parmesan, Italian_Romano, Italian_Other,
         Misc_Swiss, Misc_Brick, Misc_Muenster, Misc_Blue, Misc_Cream_Neufchatel, Misc_Hispanic, Misc_Other,
         Processed_Cheese, Processed_Foods_Spreads, 
         Imported_not_cow, Cheese_content, Consumed_as_natural)


# We have seen that from 1995, there is a gap in the Italian_Other consumption. We assume that the "Italian_Provolone", "Italian_Ricotta", Italian_Parmesan", "Italian_Romano" are now merged in the "Italian_Other" column
# We will keep the NA value in these columns, because the consumption doesn't sudently drop to 0 in 1995, but it is interesting to note that the consumption was detailed before 1995 and then certainly merged into one column
# We can make the same observation with the "Misc_Hispanic" column, but the other way. The "Misc_Other" columns drops in 1995 with the creation of this column. It is certainly the same phenomena, that has to be taken into acount during our potential calculations.
# For the collumns "Imported_not_cow", "Cheese_content", "Consumed_as_natural", we see that some data are available before/after 1995. However, we don't see any relations beetween those lines and others in the table. We will have to do our calculations with what we have. 


glimpse(cleantable)

#We think that the table is ready for computations. All the Data available is prepared, merged into one tidy table, with numerical values in every box.

