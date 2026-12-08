####First Steps####

#The first step to analyze all the data and create graphs in RStudio was to make csv.files for each
#worksheet of interest from each workbook to streamline adding data here and in QGIS.

#Next is to make sure each csv file can be entered into the environment after linking to the 
#Github repository and folder with all the files you're interested in on your computer. I did this
#by clicking and manually importing each dataset. You can also use the following code:

library(readr)
bird_and_bat_events <- read_csv("bird_and_bat_events.csv")
bird_and_bat_occurences <- read_csv("bird_and_bat_occurences.csv")
bog_events <- read_csv("bog_events.csv")
bog_occurences <- read_csv("bog_occurences.csv")
insect_events <- read_csv("Insect_events.csv")
insect_occurrences <- read_csv("Insect_occurrences.csv")
mammal_events <- read_csv("mammal_events.csv")
mammal_occurences <- read_csv("mammal_occurences.csv")
target_notes <- read_csv("target_notes.csv")
veg_north_samples <- read_csv("veg_north_samples.csv")
veg_south_samples <- read_csv("veg_south_samples.csv")

#Note that the csv.files labelled events consist of details pertaining to the sampling events
#The csv.files labelled occurrences consist of species identification, details, and more from 
#the events (can contain multiple replicates/sampling periods at the same location)
#The veg_north and veg_south samples consist of coordinates for the transects conducted 
#(this group was the only one that used transects instead of survey plots)

#####Plotting the Data#####

#I first loaded in multiple packages that could help me make better/aesthetically pleasing plots

library(ggplot2) #This package can help me create better looking graphs and plots
library(dplyr) #I added this package because of I assumed that I would have to modify the csvs further 
#within R, and this package would help me in this situation. 
library(stringr) #I can use this package to help with any character string issues such as 
#standardization of spelling within a column 
library(tidyr) #another package to help me reformat the data 

### Events Graphs ####

mammal_events$ID <- 1:nrow(mammal_events) #code for future reference that allows me to add another 
#column with unique ID numbers in a column to increase options for plotting.



#I first started by making a barplot of the events on each hillside to represent the amount of 
#sampling efforts on each hillside. I did this to better discuss the evenness/unevenness of sampling
#efforts for each BES (baseline ecological survey) and Phase1 habitat survey group.

###Mammals####
ggplot(mammal_events, aes(x = `locationID (which hill)`, fill = `locationID (which hill)`)) +
  geom_bar(position = "identity", alpha = 0.5, color = "blue") +
  labs(
    title = "Mammal Sampling on Each Slope",
    x = "North & South Slopes",
    y = "Count",
    fill = "Hillside"
  ) 
#The above code uses the data mammal_events, to make a better looking graph (aes is the aesthetic function)
#of each slope's count. 

####Target Notes####

#target notes plot - target notes were species specifically of interest and identified on
#sampling periods not geared towards sampling for those species.
ggplot(target_notes, aes(x = CommonName, fill = ScientificName)) + #tells ggplot to apply a
  #fill of the Scientific names of species
  geom_bar(position = "identity", alpha = 0.5) + #use a geom barplot, alpha determines opacity
  ylim(0,12) + #specifies the range of values on the y-axis, crucial for legibility of the graph
  labs(
    title = "Total Count of Target Notes",
    x = "Common Name",
    y = "Count",
    fill = "Scientific Name" #this line changes the legend's title
  ) 

####Bog events plot ####

#I first had to add a new column for the hillside by using the mutate function from dplyr,
#which creates new columns that are fucntions of existing variables since I want to 
#add columns equalling North when there is "NS" in the event ID column. I used grepl 
#specifically from the dplyr package because the SS and NS are part of much longer strings of text.

bog_events <- bog_events %>%
  mutate(Hillside = case_when(
    grepl("SS", eventID) ~ "south", #grepl looks for "SS" or South Slope from a longer 
    #part of text in the eventID column
    grepl("NS", eventID) ~ "north",
  ))
#You'll also want to remove NAs from the csv, as there are a lot of rows with NAs across the board
#that will make the plot look odd

clean_bog_events <- subset(bog_events, !is.na(eventID)) 
#subset function returns subset of our data with the conditions (in this case !is.na) met
#!is.na(eventID) specifically targets the removal of NAs in the eventID column

#(note there are still NAs in my data in an unused column, however I am moving on for now)

#now we're ready to make a bar plot similar to the previous two! 
ggplot(clean_bog_events, aes(x = Hillside, fill = Hillside)) +
  geom_bar(position = "identity", alpha = 0.5) + 
  ylim(0,12)
  labs(
    title = "Bog Events on Each Slope",
    x = "Hillside",
    y = "Count",
    fill = "Hillside" #this line changes the legend's title
  ) 
  #this plot shows a bias towards overall sampling events occuring at the Southern slope
  #looking at the overall database for this group shows that there is a large bog located 
  # on the Southern slope, while the Northern slope predominantly contains rivers and creeks

  ####Birds and Bats####
  bird_and_bat_events <- bird_and_bat_events %>%
    mutate(Hillside = case_when(
      grepl("SS", eventID) ~ "South", #grepl looks for "SS" or South Slope from a longer 
      #part of text in the eventID column
      grepl("NS", eventID) ~ "North",
    ))
  
  clean_bird_and_bat_events <- subset(bird_and_bat_events, !is.na(eventID)) 
  #above code preemptively cleans up this row since we are plotting it!
  #in addition to the above code, the raw dataset contains notes at the bottom so we 
  #can use base R functions to remove a range of rows with those notes
  clean_bird_and_bat_events2 <- clean_bird_and_bat_events[-c(66:73),] #i made a new object 
  #because I would rather have multiple than reupload csv files if I made a mistake
  
  ggplot(clean_bird_and_bat_events2, aes(x = Hillside, fill = Hillside)) +
    geom_bar(position = "identity", alpha = 0.5) + 
    ylim(0,40)+
  labs(
    title = "Bird & Bat Events on Each Slope",
    x = "Hillside",
    y = "Count",
    fill = "Hillside" #this line changes the legend's title
  ) 

  ###Insects Plot###
  #Do the same for the insects as well. 
  
  insect_events <- insect_events %>%
    mutate(Hillside = case_when(
      grepl("SS", eventID) ~ "south", #grepl looks for "SS" or South Slope from a longer 
      #part of text in the eventID column
      grepl("NS", eventID) ~ "north",
    ))

  #then remove the NAs as well prior to plotting
  clean_insect_events <- subset(insect_events, !is.na(eventID)) 

  #time to plot!
  ggplot(clean_insect_events, aes(x = Hillside, fill = Hillside)) +
    geom_bar(position = "identity", alpha = 0.5) + 
    ylim(0,40)+
    labs(
      title = "Insect Events on Each Slope",
      x = "Hillside",
      y = "Count",
      fill = "Hillside" #this line changes the legend's title
    ) 

  ####Vegetation Events & Plotting####
  #This plotting of the basic bar plot will be different as the vegetation sample events 
  #are separate (due to Excel worksheets having to be downloaded as csv.files one sheet at a time)

  #No need to remove NAs from these data sets, as the NAs were already removed prior to 
  #uloading to RStudio
  
  #However, I will still be adding a column for the Hillsides for future use 
  veg_north_samples <- veg_north_samples %>%
    mutate(Hillside = case_when(
      grepl("SS", eventID) ~ "South", #grepl looks for "SS" or South Slope from a longer 
      #part of text in the eventID column
      grepl("NS", eventID) ~ "North",
    ))
  
  veg_south_samples <- veg_south_samples %>%
    mutate(Hillside = case_when(
      grepl("SS", eventID) ~ "South", #grepl looks for "SS" or South Slope from a longer 
      #part of text in the eventID column
      grepl("NS", eventID) ~ "North",
    ))
  
  #Time to Plot!
  
  #But first combine the two different vegetation event sheet (we first have to make sure the rows are the same)
  #South decimal latitude is specifically written as text, so we have to make it numeric with
  #as.numeric (for plotting!) before combining the two to plot

  combined_veg <- bind_rows(
    "North" = veg_north_samples %>% mutate(across(everything(), as.character)),
    "South" = veg_south_samples %>% mutate(across(everything(), as.character)),
    .id = "source"
  )
#This is the tidied code I had to make when i kept getting an error that my rows didn't match up
  #since I am making a barplot to start it doesn't matter if certain columns are not numeric 
  #when i plot other stuff using this dataset i will turn columns back using as.numeric()
  
  ggplot(combined_veg, aes(x = Hillside, fill = Hillside)) +
    geom_bar(position = "dodge")+ #dodge specifies that I want them next to each other, not on top 
    #or overlapping in anyway
    labs(
      title = "Vegetation Transect Point Amounts Across Each Slope",
      x = "Hillside",
      y = "Count",
      fill = "Hillside"
    )
    #This plot shows a huge difference in recorded transect points, which is likely due to 
  #the frequency the different team members stopped to record what3words (later converted to coordinates)
  #however, both have a sizable number of points to cover as many habitat types as possible
  #on each hill
  
  #####Phase 1 Habitat Graphs/Plots####
  
  #The goal of this section is to finalize figures for the survey groups and their data 
  #that directly correlate to Phase 1 Habitat Survey Methods. There will be some gaps here in 
  #the figures, predominantly because of the missing values in the csv files for vegetation 
  
  #in short, there is no details for the broader taxonomic ranks of the species in south vegetation
  #sample csv, however we can plot the barplots for the genus (found on both slopes' csv files)
  #and for the habitat code type!
  
  #To plot the barplot for each habitat type you can use the following code (for the North slope)
  ggplot(veg_north_samples, aes(x = `Phase 1 Habitat Code (JNCC)`, fill = `Habitat type`)) +
    geom_bar(position = "identity", alpha = 0.5) + 
    labs(
      title = "Habitat Sample Counts on the North Slope",
      x = "Habitat Type",
      y = "Frequency",
      fill = "Habitat Type" #this line changes the legend's title
    ) +
    theme_bw() #changes the background of my plot to look a bit cleaner in my opinion

  #Before I plotted the habitat type variation for the south slope I first had to standarize 
  #the entries, as R Studio needs consistency with uppercase and lowercase characters (and spelling)
  veg_south_samples$Habitat.type <- str_to_title(veg_south_samples$Habitat.type)
  #the above code tells RStudio to specifically work in veg_south_samples in ($) the column 
  #Habitat.type (this won't make a new object), and str_to_title is the function I chose 
  #because I want each word to be capitalized on the first letter, this is much simpler than having 
  #to use ifelse or mutate(), etc. when I only have a few cases that need to be fixed. 
  
  #however this doesn't take care of a spelling error I can still see... so I get to use another line of code anyways
  #because I need RStudio to find and replace a specific spelling, I will go back to my roots and 
  #use mutate() and then str_replace_all() which should replace every occurrence of that spelling error
  veg_south_samples <- veg_south_samples %>%
    mutate(Habitat.type = str_replace_all(Habitat.type, #this line tells it where to look for the error
      c(
      "Acidid Grassland" = "Acidic Grassland"
    )))
  
  #If I'm still not confident it changed and I don't want to try to plot it again I can use the
  #the unique() function which prints each unique value in a location I tell it to:
  unique(veg_south_samples$Habitat.type) #tells it which column specifically, and I can spot mistakes easier
  
  #Now to plot the barplot for the habitat types sampled on the south slope by the vegetation group
  ggplot(veg_south_samples, aes(x = `Phase.1.Habitat.Code..JNCC.`, fill = `Habitat.type`)) +
    geom_bar(position = "identity", alpha = 0.5) + 
    labs(
      title = "Habitat Sample Counts on the North Slope",
      x = "Habitat Type",
      y = "Frequency",
      fill = "Habitat Type" #this line changes the legend's title
    ) +
    theme_bw()
#Unfortunately due to the vast difference in sampling point amount on each slope, I was unable 
  #to standardize the range of the y-axis, as the south slope just had more coordinates than 
  #the North, and more species listed. This is predominantly due to the internal difference in surveying
  #between group members within the vegetation group
  
  ####Genus Plots#####
  
  #I am plotting the counts of genus per hillside because I am interested in the broad plant 
  #diversity on each slope 
  
  #here is the code to remove NAs from the veg_south_samples csv:
  
  #this alters my current csv file by removing NAs (with !is.na(veg_south_samples$Genus))
  #and the veg_south_samples$Genus tells it which column to remove the NAs from
  veg_north_samples <- veg_north_samples[!is.na(veg_north_samples$Genus),]  
  
  #North
  ggplot(veg_north_samples, aes(x = `Genus`, fill = `Genus`)) +
    geom_bar(position = "identity", alpha = 0.5) + 
    labs(
      title = "Frequency of Genera found on the North Slope",
      x = "Genus",
      y = "Frequency of Genera",
      fill = "Genera Names" #this line changes the legend's title
    ) +
    coord_flip() + #this changes the position of the barplot so it is horizontal
    theme_bw()
  
    #South
    veg_south_samples <- veg_south_samples[!is.na(veg_south_samples$Genus),]  
    
    ggplot(veg_south_samples, aes(x = `Genus`, fill = `Genus`)) +
      geom_bar(position = "identity", alpha = 0.5) + 
      labs(
        title = "Frequency of Genera on the South Slope",
        x = "Genus",
        y = "Frequency of Genera",
        fill = "Genera Names" #this line changes the legend's title
      ) +
      coord_flip() +
    theme_bw()
    
#####AMOUNT OF SPECIES/GENERA/INVASIVES#####
    #remove nas in species first and print without length() function to see if there are any duplicates
    #or spelling mistakes. Unique() looks at unique values and doesn't count duplicates
    #length() in this situation returns the count of unique species(spp) or genera
    veg_south_samples <- veg_south_samples[!is.na(veg_south_samples$Species),]
    veg_north_samples <- veg_north_samples[!is.na(veg_north_samples$Species),]
    
    unique(veg_north_samples$Species) #20 species
    unique(veg_south_samples$Species) #49 species

####Plant Species####
    #Now to get the unique species count & genera count
    northveg_spp <- length(unique(veg_north_samples$Species))
    print(northveg_spp) #20 species 
    
    southveg_spp <- length(unique(veg_south_samples$Species))
    print(southveg_spp) #49 species
    
####Plant Genera Count######
    unique(veg_north_samples$Genus) #18 genera
    northveg_genera <- length(unique(veg_north_samples$Genus))
    print(northveg_genera) #18 genera
    
    unique(veg_south_samples$Genus) #43 genera
    southveg_genera <- length(unique(veg_south_samples$Genus))
    print(southveg_genera) #43 genera
    
###Invasive Plants####
   #### #I am hoping to look at the frequency of invasive plants ####### 
      #FINISH THIS SOON##  
   
   ######Baseline Ecological Survey (BES) Section ##### 

###Bat & Bird Plots ####
  #first step is to add a column for slope type (Hillside), and I won't add another column for Bird or Bat as 
    #I can use the order column (Aves = Birds, Chiroptera = Bats)
    bird_and_bat_occurences <- bird_and_bat_occurences %>%
      mutate(Hillside = case_when(
        grepl("SS", eventID) ~ "south", #grepl looks for "SS" or South Slope from a longer 
        #part of text in the eventID column
        grepl("NS", eventID) ~ "north",
        is.na(eventID)~NA, #if there are NAs, keep them as NAs in the data until if/when I remove them
      ))
    
    #Now to remove NAs and any odd rows/columns with characters that don't make sense (e.g. repeat of header in the data)
    bird_and_bat_occurences <- bird_and_bat_occurences[!is.na(bird_and_bat_occurences$eventID),]  

    bird_and_bat_occurences <- bird_and_bat_occurences[-c(50,100), ] #removed row 50 and 100 that had repeats of header
    bird_and_bat_occurences <- bird_and_bat_occurences[, -c(21:26)] #removed a range of columns that were blank 
    bird_and_bat_occurences <- bird_and_bat_occurences[, -c(16,19,20)] #removed last few columns that were blank
    
    #Now to plot the data for just Birds using subset() function 
    ggplot(subset(bird_and_bat_occurences, class=="Aves"), aes(x = `family`, fill = `Hillside`)) +
      geom_bar(position = "dodge", alpha = 0.5) + 
      labs(
        title = "Families Found on Each Slope for the Class Aves (Birds)",
        x = "Families",
        y = "Frequency of Families",
        fill = "Hillside" #this line changes the legend's title
      ) +
      coord_flip() + #this changes the position of the barplot so it is horizontal 
    theme_bw() #changes the background and other details of the plot which I think is cleaner
    
    #Then we plot the data for just Chiroptera (Bats) using the subset() function 
    ggplot(subset(bird_and_bat_occurences, class=="Mammalia"), aes(x = `family`, fill = `Hillside`)) +
      geom_bar(position = "dodge", alpha = 0.5) + 
      labs(
        title = "Families Found on Each Slope for the Class Mammalia (Bats)",
        x = "Families",
        y = "Frequency of Families",
        fill = "Hillside" #this line changes the legend's title
      ) +
      coord_flip() + #this changes the position of the barplot so it is horizontal 
      theme_bw() #changes the background and other details of the plot which I think is cleaner
    
    #prior to plotting the bird species I have to ensure that the entries are standardized with 
    #no spelling or capitalization mistakes 
    bird_and_bat_occurences <- bird_and_bat_occurences %>%
      mutate(scientificName = str_replace_all(scientificName, #this line tells it where to look for the error
                                            c( #this is the start of telling it what needs to be fixed (I used the rough plot to get these values)
                                              "Turdus illiacus" = "Turdus iliacus",
                                              "Phylloscopus inornatus" = "Phyloscopus inornatus",
                                              "Fringillia coelebs" = "Fringilla coelebs",
                                              "Fingillia coelebs" = "Fringilla coelebs",
                                              "Fingilla coelebs" = "Fringilla coelebs",
                                              "Corvus modedula" = "Coloeus monedula",
                                              "Corvus monedula" = "Coloeus monedula",
                                              "Certhia familaris" = "Certhia familiaris",
                                              "Corvus corax" = "Corvus cornix"
                                            )))
    
    #bird species plots 
    ggplot(subset(bird_and_bat_occurences, class=="Aves"), aes(x = `scientificName`, fill = `Hillside`)) +
      geom_bar(position = "dodge", alpha = 0.7) + 
      scale_fill_manual(
        values = c("north" = "blue3", "south" = "forestgreen") #scale_fill_manual and the vector lets 
        #me specify the colors used instead of default
      )+
      labs(
        title = "Species Found on Each Slope for the Class Aves (Birds)",
        x = "Species",
        y = "Frequency of Species",
        fill = "Hillside" #this line changes the legend's title
      ) +
      coord_flip() + #this changes the position of the barplot so it is horizontal 
      theme_bw() #changes the background and other details of the plot which I think is cleaner
    
    
  #prior to plotting the bat species, I have to ensure the entries are standardized with no 
    #spelling or capitalization errors -> got these mistakes from plotting the below graph 
    bird_and_bat_occurences <- bird_and_bat_occurences %>%
      mutate(scientificName = str_replace_all(scientificName, #this line tells it where to look for the error
                                              c( #this is the start of telling it what needs to be fixed 
                                                "Pleoctus austriacus" = "Plecotus austriacus",
                                                "Plectous austriacus" = "Plecotus austriacus",
                                                "Plectous asutriacus" = "Plecotus austriacus",
                                                "Plectous auritus" = "Plecotus auritus",
                                                "Plectos auritus" = "Plecotus auritus",
                                                "Pipistellus pipistrellus" = "Pipistrellus pipistrellus",
                                                "Myotis natterei" = "Myotis nattereri"
                                              )))
    
    #Now I am going to plot species specific plots for each slope and class - I added & occurenceStatus to only count the 1s (presence) as without it 
    #the barplot function counted the 0s as present as well (this is because it operates with counts with parameters)
    ggplot(subset(bird_and_bat_occurences, class=="Mammalia" & occurrenceStatus == "1"), aes(x = `scientificName`, fill = `Hillside`)) +
      geom_bar(position = "dodge", alpha = 0.7) + 
      scale_fill_manual(
        values = c("north" = "blue3", "south" = "forestgreen") #scale_fill_manual and the vector lets 
        #me specify the colors used instead of default
      )+
      labs(
        title = "Species Found on Each Slope for the Class Mammalia (Bats)",
        x = "Species",
        y = "Frequency of Species",
        fill = "Hillside" #this line changes the legend's title
      ) +
      coord_flip() + #this changes the position of the barplot so it is horizontal 
      theme_bw() #changes the background and other details of the plot which I think is cleaner
    
    ####Bird and Bat Species & Family Info#### FINISH THIS BELOW #####
    
    #didn't remove nas in species first/family due to the inclusion of recording events that failed, don't want to remove that data yet.
    #First going to print without length() function to see if there are any duplicates
    #or spelling mistakes. Unique() looks at unique values and doesn't count duplicates
    #length() in this situation returns the count of unique species(spp) or family
    
    unique(bird_and_bat_occurences$scientificName) #64 species (includes NAs) for birds & bats

    ####Aves/Chiroptera Species#### 
    #Now to get the unique species count & family count
    bat_family <- length(unique(na.omit(bird_and_bat_occurences$family[bird_and_bat_occurences$class == "Mammalia"])))
    #I used length to return the exact count. na.omit() ignores the NAs in the family category 
    #if there are any. I filtered to only look at the class Mammalia, I had to format it a bit different in this situation
    #since I used the unique() function that doesn't like having a second argument separated by a comma.
    print(bat_family) #2 families (Makes sense, Rhinolophidae and Vespertilionidae)
    
    #modified code as above but in the scientificName column to calculate for species. I also 
    #added a second condition so only 1s (presence) are counted in the occurrenceStatus column 
    #since we calculated presence/absence from AudioMoth recording devices.
    bat_spp <- length(unique(na.omit(bird_and_bat_occurences$scientificName
                                     [bird_and_bat_occurences$class == "Mammalia" &
                                         bird_and_bat_occurences$occurrenceStatus == "1"])))
    print(bat_spp) #15 detected species 
    
    #Unique family counts 
    bird_family <- length(unique(na.omit(bird_and_bat_occurences$family[bird_and_bat_occurences$class == "Aves"])))
    print(bird_family) #23 families
    
    #Unique species
    bird_spp <- length(unique(na.omit(bird_and_bat_occurences$scientificName
                                     [bird_and_bat_occurences$class == "Aves"])))
    print(bird_spp) #45 unique species

    ####Benthic Invertebrates Plots & Counts####
    #I first started by removing rows with NAs and the one row with a note about the data
    bog_occurences <- bog_occurences[-c(14,17,18),] #targets the specifc rows 
    
    #Now i need to update some of the NAs in the eventID column to what they should be named 
    #I could've used mutate here with a rule about how to name each NA however I would rather do it
    #the long way just in case the data gets mixed up 
    bog_occurences$eventID[3] <- "SS-INV-PD-139-2" #renames the contents of row 3 to the name I want
    bog_occurences$eventID[7] <- "SS-INV-PD-149-2"
    bog_occurences$eventID[10] <- "SS-INV-PD-149-4"
    bog_occurences$eventID[12] <- "SS-INV-PD-149-5"
    
    #I also went ahead and added a column for the "Hillside" value as well 
    bog_occurences <- bog_occurences %>%
      mutate(Hillside = case_when(
        grepl("SS", eventID) ~ "south", #grepl looks for "SS" or South Slope from a longer 
        #part of text in the eventID column
        grepl("NS", eventID) ~ "north",
        is.na(eventID)~NA, #if there are NAs, keep them as NAs in the data until if/when I remove them
      ))
    
    #Now that my eventID column is fixed  and I added 'Hillside' I will move on to 
    #plotting the identifications per hillside. I used subset to change the data, and used
    #!is.na(scientificName) to ignore any NAs within that column without removing them from the data
    ggplot(subset(bog_occurences, !is.na(scientificName)), aes(x = `scientificName`, fill = `Hillside`)) +
      geom_bar(position = "dodge", alpha = 0.5) + #changed from identity to have the bars separate
      scale_fill_manual( #changes the color scheme from default to the specific colors I want
        values = c("north" = "blue3", "south" = "forestgreen"))+
      labs(
        title = "Count of Specimens (Order, Family, Genus, & Species) on the Slopes",
        x = "Specimens (Order, Family, Genus, & Species)",
        y = "Count of Specimens",
        fill = "Hillside" #this line changes the legend's title
      ) +
      coord_flip()+
    theme_bw()
    
    #I am also going to go ahead and count the unique IDs (without NAs) for the bog occurences
    unique(bog_occurences$scientificName) #just to see how many values/check for mistakes, NAs
    #I need to remove "N/A" or filter them out. I will be filtering them out due to not wanting 
    # to remove another value/risk messing up the data 
    bog_occurences %>%
      filter(scientificName != "N/A", !is.na(scientificName)) %>% #filters for the specific value
      #"N/A" and ignores it and the other NAs in that specific column (scientificName)
      pull(scientificName) %>% #pull is a function I recently learned about that extracts that specific column
      #from the data so we can run unique() on it 
      unique()
    #the output provides all unique values into the console, so I manually counted these IDs
    #unique specimens: 7 
    
    ####Terrestrial Invertebrates##### 
    #First step is to create a column in the insect_occurences for the Hillside (North and South)
    insect_occurrences <- insect_occurrences %>% #mutate() allows for creation, modify and delete columns 
      mutate(Hillside = case_when( #case_when allows for multiple ifelse() or grepl() functions
        grepl("^SS-", occurrenceID) ~ "south", #grepl looks for "SS" or South Slope from a longer 
        #part of text in the occurence column
        grepl("^NS-", occurrenceID) ~ "north", #added ^NS- to tell R to only look at the beginning of that column (^)
        #I also added the - to match the beginning of the values of the column since it is "SS-NS.." etc.
      ))
    #I used occurrenceID since the team who put together the database decided to put NAs in the eventID column 
    #where the previous event continues, instead of repeating the information. 
    #This way, I didm't rename each row manually or worry about messing up the data
    
    ####Plotting Species Abundance (Separated by Slope) of Terrestrial Invertebrates
    
    #First started by making a separate database for north and south to plot species abundance
    plot_insect_north <-insect_occurrences %>% #making a separate object for plotting convenience
      filter(Hillside == "north") %>%  #only looks at the North hillside
      group_by(scientificName, Hillside) %>% #tells R what to group by (Hillside and scientificName)
      summarise(
        Total_Abundance = sum(organismQuantity, na.rm = TRUE) #removes the nas, and sums values in organismQuantity
      )
    
    #south 
    plot_insect_south <-insect_occurrences %>% #making a separate object for plotting convenience
      filter(Hillside == "south") %>%  #only looks at the South hillside
      group_by(scientificName, Hillside) %>% #tells R what to group by (Hillside and scientificName)
      summarise(
        Total_Abundance = sum(organismQuantity, na.rm = TRUE) #removes the nas, and sums values in organismQuantity
      )
    
    #I did go through both datasets and I have to fix some spelling errors similar to the bat/bird data
    insect_occurrences <- insect_occurrences %>% #did it in the general database to rerun previous code for simplicity
      mutate(scientificName = str_replace_all(scientificName, #this line tells it where to look for the error
                                              c( #this is the start of telling it what needs to be fixed
                                                "Aranae" = "Araneae",
                                                "Coleoptera " = "Coleoptera"  #the red is why they were being treated separately
                                              )))
    
    #Now to plot each hillside - one at a time for legibility. facet_wrap() would not help due to the volume of data
    
    #North Plot
    ggplot(plot_insect_north, aes(x = scientificName, y = Total_Abundance)) +
      geom_col(fill = "purple") + #chose to color one color instead of making it chaotic
      labs(
        title = "Total Insect Abundance on North Slope",
        x = "Specimen Names (Class, Order, Family, Genus, Species",
        y = "Total Abundance"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1)) #adjusts the position of the x axis
    #rotates 45% for example
    
    #South Plot 
    southplot <- ggplot(plot_insect_south, aes(x = scientificName, y = Total_Abundance)) +
      geom_col(fill = "skyblue") + #chose to color one color instead of making it chaotic
      labs(
        title = "Total Insect Abundance on South Slope",
        x = "Specimen Names (Class, Order, Family, Genus, Species",
        y = "Total Abundance"
      ) +
      theme_minimal() +
        theme(axis.text.x = element_text(angle = 45, hjust = 1))  #adjusts the position of the x axis
        #rotates 45% for example
      

    #Code to save my graph with certain parameters 
    ggsave("insectabundance_southslope.png", plot = southplot, width = 14, height = 6, units = "in", dpi = 300)
    
    
    ####Unique Taxon in Insect Group####
  #even though i made datasets for plotting, I will be using the edited insect_occurrences database 
    #since I want the unique taxonomic ranks found across each slope, however I will be
    #using the plot_insect_north and plot_insect_south to compare each site 
    unique_insects_slopes <- length(unique(insect_occurrences$scientificName))
    print(unique_insects_slopes)
    #77 unique taxonomic groups across both slopes 
    
    unique_insects_north <- length(unique(plot_insect_north$scientificName))
    print(unique_insects_north)
    #56 unique species on North Slope 
    
    unique_insects_south <- length(unique(plot_insect_south$scientificName))
    print(unique_insects_south)
    #37 unique species on South Slope 
    
    #NOTE: doesn't calculate shared species between slopes 
    
    ###Alpha Diversity####
    
    #North calculations
    bat_spp_north <- length(unique(na.omit(bird_and_bat_occurences$scientificName
                                     [bird_and_bat_occurences$class == "Mammalia" &
                                         bird_and_bat_occurences$occurrenceStatus == "1" &
                                         bird_and_bat_occurences$Hillside == "north"])))
    print(bat_spp_north) #15 species on North hill
    
    #have to make a column for Hillside in mammals first 
    mammal_occurences <- mammal_occurences %>%
      mutate(Hillside = case_when(
        grepl("SS", eventID) ~ "south", #grepl looks for "SS" or South Slope from a longer 
        #part of text in the eventID column
        grepl("NS", eventID) ~ "north",
      ))
    
    mammal_spp_north <- length(unique(na.omit(mammal_occurences$ScientificName
                                              [mammal_occurences$Hillside=="north"])))
    print(mammal_spp_north) #2 unique species for mammals on north slope
    
    bog_spp_north <- length(unique(na.omit(bog_occurences$scientificName
                                           [bog_occurences$Hillside=="north"])))
    print(bog_spp_north) #1 species 
    bird_spp_north <- length(unique(na.omit(bird_and_bat_occurences$scientificName
                                           [bird_and_bat_occurences$class == "Aves" &
                                               bird_and_bat_occurences$occurrenceStatus == "1" &
                                               bird_and_bat_occurences$Hillside == "north"])))
    print(bird_spp_north) #37 species
    
    #South calculations 
    bat_spp_south <- length(unique(na.omit(bird_and_bat_occurences$scientificName
                                           [bird_and_bat_occurences$class == "Mammalia" &
                                               bird_and_bat_occurences$occurrenceStatus == "1" &
                                               bird_and_bat_occurences$Hillside == "south"])))
    print(bat_spp_south) #8 species on South hill 
    
    mammal_spp_south <- length(unique(na.omit(mammal_occurences$ScientificName
                                              [mammal_occurences$Hillside=="south"])))
    print(mammal_spp_south) #2 unique species 
    bog_spp_south <- length(unique(na.omit(bog_occurences$scientificName
                                           [bog_occurences$Hillside=="south"])))
    print(bog_spp_south) #8 unique taxon 
    bird_spp_south <- length(unique(na.omit(bird_and_bat_occurences$scientificName
                                           [bird_and_bat_occurences$class == "Aves" &
                                               bird_and_bat_occurences$occurrenceStatus == "1" &
                                               bird_and_bat_occurences$Hillside == "south"])))
    print(bird_spp_south) #36 species on South hill 

    
    #Species per slope - alpha diversity of slopes 
    total_taxon_north <- northveg_spp + unique_insects_north + bat_spp_north + mammal_spp_north + bog_spp_north + bird_spp_north
    print(total_taxon_north) #131 total species / lowest taxonomic ranks
      
    total_taxon_south <- southveg_spp + unique_insects_south + bat_spp_south + mammal_spp_south + bog_spp_south + bird_spp_south
    print(total_taxon_south) #140 total species / lowest taxonomic ranks 
    
   ####Invasives/Noxious weeds Count#### uses table() function which creates and returns contingency tables (counts) based on values entered
    # Species name I am interested in (scientific since common names vary)
    nox_targets <- c("Cirsium vulgare", "Rumex crispus", "Rumex obtusifolius", "Senecio jacobaea")
    
    #calculating occurrence of each noxious weed per slope
    table(veg_north_samples$scientificName)[nox_targets] #counts come from scientificName column
    #Senecio jacobaea is common ragwort has 2 occurrences on north slope
    
    table(veg_south_samples$scientificName)[nox_targets]
    #Senecio jacobaea is common ragwort and has 1 occurrence on south slope
    
    #Species I am interested in (Invasives) 
    invas_targets <- c("Rhododendron ponticum", "Reynoutria japonica", "Lysichiton americanus")
    
    table(veg_north_samples$scientificName)[invas_targets]
    #No occurrences of these invasive species on north slope 
    
    table(veg_south_samples$scientificName)[invas_targets]
    #Rhododendron ponticum had 7 occurrences on the southern slope 
    
    #You have reached the end of the code ! Congrats. 
    


