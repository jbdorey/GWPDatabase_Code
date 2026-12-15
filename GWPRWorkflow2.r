# This code was written in order to: 
  # Calculate GWP* of recipes that contain recipes within; this is for foods reported in the
  # most-recent Australia health survey
# This code was written by: 
  # Dr Elizabeth Neale, Senior Lecturer in Nutrition and Dietetics at the University of Wollongong and
  # Dr James B. Dorey, Lecturer in Biological Sciences at the University of Wollongong 
# This code was written starting: 
  # 2026-07-15
# For help or queries please contact: 
  # elizan@uow.edu.au

#### 0.0 Script preparation ####
  ##### 0.1 Working directory ####
# Choose the path to the root folder in which all other folders can be found
  # James' path
RootPath <- "/Users/jamesdorey/Desktop/Uni/My_papers/GWP_foods/GWPDatabase_Code"
  # Cass' path
RootPath <- normalizePath("C:/Users/elizan/OneDrive - University of Wollongong/Elizabeth/GWP-AUSNUT database/GWPDatabase_Code-main")

# Set the working directory
setwd(RootPath)

  ##### 0.2 Install packages (if needed) #####
# (1) define the packages that we want
# Choose packages that need to be installed/loaded
list.of.packages <- c("tidyr",      #  Part of the tidyverse
                      "magrittr",   # to use pipes
                      "dplyr",      #  Part of the tidyverse
                      "tibble",     # To use tibbles
                      "stringr",    #  Part of the tidyverse — works with text strings
                      "tidyselect", 
                      "readr",      # This lets you read in tab and comma-separated files
                      "readxl"      # This will let you read in excel files
                      )

# (2) check if they are installed
# Find the packages that aren't yet installed to install if needed 
# (this is simply a text vector)
uninstalled.packages <- list.of.packages[!list.of.packages %in% installed.packages()[,1]]

# (3) install those that are not yet installed
# List the new (not installed) packages and then if there are any, install them.
utils::install.packages(pkgs = c(uninstalled.packages)) 

# (4) load the packages in to you R session
# Load all packages from the list specified above,
base::lapply(X = c(list.of.packages), 
             FUN = library, 
             character.only = TRUE)

#### 1.0 Read data ####
  ##### 1.1 Database ####
  # Let's read in the excel spreadsheet foudn at the path below
newDB_all <- readxl::read_xlsx(path = "dataR/AUSNUT 2023 - GWP mapping.xlsx",
                                # Read in the sheet called "NEW NUT DB 2026"
                              sheet = "GWP_AUSNUT2023 database_Liz", 
                                # Skip the first four rows to get the column headers correct
                              skip = 0, 
                              na = c("", "NA"),
                                # Ask R to "guess" the type of data in each column across all 3800 rows
                              guess_max = 3800) %>%
    # Let's take the original column names and start to simpify them to make our lives easier
  setNames(object = ., colnames(.) %>% 
              # Let's first replace the spaces here with underscores (which R prefers to read)
             stringr::str_replace_all(" ", "_") %>%
              # Remove all special characters that are ? OR ( OR ) OR % OR /
             stringr::str_remove_all("\\?|\\(|\\)|\\%|\\/|\\*|\\,") %>%
              # Replace all hyphens with underscores
             stringr::str_replace_all("-", "_") %>% 
              # Remove the underscores that occur at the END ($) of a string
             stringr::str_remove_all("_$|^_") %>% 
              # Replace double underscores with single ones 
             stringr::str_replace_all("__","_")) %>% 
 #If Nut_Content is empty, copied nut content from 2011-13. If Nut_Content is
  # non-numeric, deleted (n = 1). 
   dplyr::rename(GWP_pg = GWP_Value_per_Gram) %>%
    # Make a new column to label recipes
  dplyr::mutate(Derivation = dplyr::if_else(is.na(GWP_pg),
                                           "Recipe", "Ingredient")) %>%
  dplyr::select(!tidyselect::starts_with("..."))
  # Filter this database to then run through the functions, while leaving "all" unfiltered to find GWP
newDB_filtered <- newDB_all %>% 
  # Remove those that aren't ready to be run yet 
  dplyr::filter(!Matched %in% c("COOKED", "UNSURE", "NO MATCH", "YES")) 

  ##### 1.2 Recipes ####
  # Read in the recipes database from ABS website
  # Please pop in the link to where it was downloaded from 
  # https://www.foodstandards.gov.au/science-data/food-nutrient-databases/ausnut/data-files
recipeDB <- readxl::read_xlsx(path = "dataR/AUSNUT 2023 - GWP mapping.xlsx",
                                # Read in the sheet called "Recipe file"
                              sheet = "Recipe file", 
                                # Skip the first four rows to get the column headers correct
                              skip = 0, 
                              na = c("", "NA"),
                                # Ask R to "guess" the type of data in each column across all 3800 rows
                              guess_max = 20000) %>%
  # Let's take the original column names and start to simpify them to make our lives easier
  setNames(object = ., colnames(.) %>% 
             # Let's first replace the spaces here with underscores (which R prefers to read)
             stringr::str_replace_all(" ", "_") %>%
             # Remove all special characters that are ? OR ( OR ) OR % OR /
             stringr::str_remove_all("\\?|\\(|\\)|\\/|\\%|\\*|\\,") %>%
             # Remove the underscores that occur at the END ($) of a string
             stringr::str_remove("_$") %>% 
             # Replace double underscores with single ones 
             stringr::str_replace_all("__","_")) %>%
  # Remove foods that don't match the database yet
  dplyr::filter(!Ingredient_survey_ID == "Not AUSNUT food") %>%
  dplyr::mutate(Ingredient_survey_ID = as.numeric(Ingredient_survey_ID)) %>% 
  # Remove the empty numbered column 
  dplyr::select(!tidyselect::starts_with("...")) %>% 
  # Rename the ingredient GWP with weight change
  dplyr::rename(GWP_wwc_Recipe = `Ingredient_GWP_per_gram_including_nested_recipes_with_weight_change`) %>% 
  dplyr::left_join(., y = newDB_filtered %>%
                     dplyr::select(AUSNUT_2023_Survey_ID, GWP_pg) %>%
                     dplyr::filter(complete.cases(GWP_pg)),
                   by = c("Ingredient_survey_ID" = "AUSNUT_2023_Survey_ID"))

#### 2.0 Extract Ingredients ####
  ##### 2.1 Prepare data ####
# For this example, lets take one AUSNUT_2023_Survey_ID at a time and try to figure out the content 
  # Come back to "22202005"
testSurvey <- newDB_filtered %>%
  # For the sake of the functions, remove all of the non-recipe rows
  # ONLY select the rows that are recipes
  dplyr::filter(Derivation == "Recipe") %>% 
  dplyr::group_by(dplyr::row_number()) %>%
  dplyr::group_split()
  
  ##### 2.2 Create functions ####
ingredientSearcher <- function(
    dataIn = testSurvey[[1095]], # Mince [[1095]]
    recipeDB_in = recipeDB
){
  Overall_SurveyID <- dataIn$AUSNUT_2023_Survey_ID
  Overall_FoodName <- dataIn$AUSNUT_2023_Food_name
  # First of all, let's look to find the Ingredient_survey_ID 
  surveyID_db <- recipeDB_in %>% 
      # Take out the rows that match only the Survey_IDs for our first recipe
    dplyr::filter(., Survey_ID == Overall_SurveyID) %>%
      # Group them by row and split them into a list
    dplyr::group_by(dplyr::row_number()) %>%
    dplyr::group_split()
  
    # Test if there was a recipe found at all
  recipeFoundTest <- nrow(surveyID_db %>% dplyr::bind_rows()) > 0
    
  
    # Make  function to keep searching until it runs out of nested recipes
  nestedSearcher <- function(nestedDataIn = surveyID_db[[1]]){

    # Take the over-arching weight of the initial product and MULTIPLY it by the weight change
    productWeight <- nestedDataIn$Ingredient_Weight_g
    totalWeightChange <- nestedDataIn$Total_weight_change
    
    # Search for recipes
    recipeFound <- recipeDB_in %>% 
      # Take out the rows that match only the Survey_IDs for our first recipe
      dplyr::filter(Survey_ID == nestedDataIn$Ingredient_survey_ID) 
    
    if("weightChange" %in% colnames(nestedDataIn)){
      priorWeightChange <- nestedDataIn$weightChange
      # Count cumulative weight change
      recipeFound <- recipeFound %>%
        dplyr::mutate(cumulativeWeightChange = weightChange*priorWeightChange) 
      }else{
        priorWeightChange = 1
          # Count cumulative weight change
        recipeFound <- recipeFound %>%
          dplyr::mutate(cumulativeWeightChange = 1*priorWeightChange) 
        }
      # if("priorZero" %in% colnames(nestedDataIn)){
      #   priorZeroTEST <- nestedDataIn$priorZero  
      # }else{
      #   priorZeroTEST <- FALSE
      # }
    
      
    
    recipeFound <- recipeFound %>%
      # Add in prior weight change in required
      dplyr::mutate(Ingredient_Weight_g = Ingredient_Weight_g*priorWeightChange) %>% 
          #     # Add in the priorZeroTEST from the level above
          #     dplyr::mutate(priorZero = priorZeroTEST) %>% 
          #     # Set priorZero initially
          #     dplyr::mutate(priorZero = dplyr::if_else(Total_weight_change == 0 | priorZero == TRUE,
          #                                              TRUE, FALSE)) %>% 
          #       # Save the original weight change internally 
          #     dplyr::mutate(Total_weight_change = dplyr::if_else(
          #       priorZero == TRUE, 0,
          #       Total_weight_change)) %>% 
      # If the weight change is == zero, then pass in the recipe above's weight change
          #   dplyr::mutate(Total_weight_change = dplyr::if_else(
          #     Total_weight_change == 0,
          #     totalWeightChange, 
          #     (Total_weight_change*(1/(1-(-(totalWeightChange)/100))))
          #      )) %>%
      dplyr::mutate(totalWeight = Ingredient_Weight_g %>% sum(., na.rm = TRUE),
                    proportionWeight = (Ingredient_Weight_g/totalWeight),
                    correctedWeight = proportionWeight*productWeight,
                    # Get the weight change
                    weightChange = dplyr::if_else(
                      Total_weight_change == 0,
                      (1/(1-(-(totalWeightChange)/100))),
                      (1/(1-(-(Total_weight_change*(1/(1-(-(totalWeightChange)/100))))/100)))
                      ),
                    .before = Ingredient_Weight_g)  %>%
      dplyr::mutate(final = "NO", .before = 1)
    

      # If the recipe provided is the end-of-the-line, then just return the input
    if(nrow(recipeFound) == 0){
      recipeFound <- nestedDataIn %>%
        dplyr::mutate(totalWeight = Ingredient_Weight_g %>% sum(., na.rm = TRUE),
                      proportionWeight = (Ingredient_Weight_g/totalWeight),
                      correctedWeight = proportionWeight*productWeight,
                      # Get the weight change
                      weightChange = dplyr::if_else(
                        Total_weight_change == 0,
                        (1/(1-(-(totalWeightChange)/100))),
                        (1/(1-(-(Total_weight_change*(1/(1-(-(totalWeightChange)/100))))/100)))
                      ),
                      .before = Ingredient_Weight_g)  %>%
        dplyr::mutate(final = "YES", 
                      .before = 1) 
      # Add in the required columns, if they are missing
      if(!any(colnames(recipeFound) %in% "correctedWeight")){
        recipeFound <- recipeFound %>%
          dplyr::mutate(correctedWeight = NA_integer_)
      }
      
    }
    # Return the data
    return(recipeFound)
  }
  
    # Run a loop that checks for the length (number of) ingredients that are NOT at the final level
    # and keep running that loop until we reach thefinal level of every single recipe
    # We are interested in collating all of the ingredients in "completedIngredients"
         # Set an inital "placeholder" loopList
         incompleteIngredients <- surveyID_db 
         # make an empty df called completedIngredients
         completedIngredients <- dplyr::tibble()
    # Run the while loop
  while(length(incompleteIngredients) > 0){
      # Apply the first nestedSearcher Function to create a loopList
    loopList <- lapply(
      X = incompleteIngredients,
      FUN = nestedSearcher
    ) 
    # Take out the completed ingredients from loopList and bind them together
    completedIngredients <- completedIngredients %>% 
      dplyr::bind_rows(lapply(
        X = loopList,
        FUN = function(x){
          x <- x %>%
            dplyr::filter(final == "YES")
          }
        ) %>%
          dplyr::bind_rows())
    # Bind any ingredients from loopList that require further searching
    incompleteIngredients <- lapply(
      X = loopList,
      FUN = function(x){
        x <- x %>%
          dplyr::filter(final == "NO")
      }
    ) %>%
      dplyr::bind_rows() %>% 
      # Every time the loop runs and turns out incomplete recipes, replace the ingredient weights
      # with the corrected ones
      dplyr::mutate(Ingredient_Weight_g = correctedWeight) %>%
    # Group them by row and split them into a list
      dplyr::group_by(dplyr::row_number()) %>%
      dplyr::group_split()
  } # END while(length(incompleteIngredients) > 0)
  
         if(recipeFoundTest){
  # For ingredients that reached their final level right away
completedIngredients <- completedIngredients %>%
  dplyr::mutate(correctedWeight = dplyr::if_else(
    is.na(correctedWeight), Ingredient_Weight_g, correctedWeight)) %>%
    # Add in the OVERALL AUSNUT_2023_Survey_ID from the top-level
  dplyr::mutate(OVERALL_Survey_ID = dataIn$AUSNUT_2023_Survey_ID) %>%
  dplyr::relocate(OVERALL_Survey_ID, .before = 1) %>%
  # Add in the OVERALL survey name from the top-level
  dplyr::mutate(Overall_FoodName = Overall_FoodName) %>%
  dplyr::relocate(Overall_FoodName, .after = 1) %>%
    # OVERWRITE the correctedWeight data with the Ingredient_Weight_g coumn
  dplyr::mutate(Ingredient_Weight_g = correctedWeight) %>% 
  dplyr::select(!tidyselect::any_of(c("final", "dplyr::row_number()", "correctedWeight", 
                                      "totalWeight","proportionWeight"
                                      ))) %>%
  # Add a warning column for failed foods
  dplyr::mutate(recipeFoundTest = recipeFoundTest)
         }else{ 
           # What happens if there is no recipe? We output a line in the data to identify the problem foods
           completedIngredients <- recipeDB_in %>%
             dplyr::filter(!dplyr::row_number() > 0) %>%
             dplyr::mutate(OVERALL_Survey_ID = NA_integer_, 
                           Overall_FoodName = NA_character_, 
                           .after = 1) %>% 
             dplyr::bind_rows(dplyr::tibble(
               OVERALL_Survey_ID = Overall_SurveyID,
               Overall_FoodName = Overall_FoodName
             )) %>%
             # Add a warning column for failed foods
             dplyr::mutate(recipeFoundTest = recipeFoundTest)
             
}

# Return the final object from the ingredientSearcher function
return(completedIngredients)
} # END ingredientSearcher function
  

  ##### 2.3 Run function ####
  # Extract all of the ingredients into a dingle object called "extractedData"
extractedData <- parallel::mclapply(
  X = testSurvey[1095],
  FUN = ingredientSearcher,
    # ON PC you will need to set mc.cores to = 1
  mc.cores = 14) %>% 
  dplyr::bind_rows()

# look at 18103048

# Save this version of the data as a .csv fiel to start
readr::write_excel_csv(extractedData, "outputsR/2.3_extractedData.csv")
if(!exists("extractedData")){
  extractedData <- readr::read_csv("outputsR/2.3_extractedData.csv")
}

##### 2.4 Calculate values ####
  # Calculate the GWP per ingredient
GWP_ingredient <- extractedData %>%
  dplyr::select(
      # Select a subset of columns, the below pairs are associated with each other
    OVERALL_Survey_ID, Overall_FoodName, 
    Survey_ID, Food_name, 
    Ingredient_survey_ID, Ingredient_food_name,
    Ingredient_Weight_g, recipeFoundTest, Total_weight_change,
    weightChange) %>%
  dplyr::left_join(
    newDB_all %>% 
      dplyr::select(AUSNUT_2023_Survey_ID, GWP_pg),
    by = c("Ingredient_survey_ID" = "AUSNUT_2023_Survey_ID")
  ) %>%
    # Apply the GWP weight change 
  dplyr::mutate(GWP_pg_converted = GWP_pg * weightChange) %>%
  dplyr::group_by(OVERALL_Survey_ID) %>%
    # Calculate the overall proportion weight for each ingredient in the OVERALL recipe
  dplyr::mutate(ingrW_noNA = dplyr::if_else(is.na(GWP_pg), NA_integer_, Ingredient_Weight_g)) %>%
  dplyr::mutate(OVERALL_propWeight_noNA = ingrW_noNA/sum(ingrW_noNA, na.rm = TRUE)) %>%
    # Calculate the gwp and weight
  dplyr::mutate(GWP_ingredient = (OVERALL_propWeight_noNA * GWP_pg_converted))
  
# Calcualte the total GWP per recipe
GWP_recipe <- GWP_ingredient %>%
    # This is STILL GROUPED by OVERALL_Survey_ID!
  dplyr::mutate(recipeGWP = sum(GWP_ingredient, na.rm = TRUE) %>% 
                  format(scientific = FALSE)) %>%
  dplyr::distinct(OVERALL_Survey_ID, Overall_FoodName, recipeGWP)

# Save this version of the data as a .csv fiel to start
readr::write_excel_csv(GWP_recipe, "outputsR/2.4_GWP_recipe.csv")
if(!exists("GWP_recipe")){
  GWP_recipe <- readr::read_csv("outputsR/2.4_GWP_recipe.csv")
}







#### 3.0 Statistics ####
TEST <- extractedTEMP %>%
  dplyr::group_by(OVERALL_Survey_ID) %>%
  dplyr::mutate(gwp_summed = sum(as.numeric(GWP_pg), na.rm = TRUE)) %>%
  dplyr::distinct(OVERALL_Survey_ID, .keep_all = TRUE) %>% 
  dplyr::select(OVERALL_Survey_ID, Overall_FoodName, gwp_summed)










