# Welcome to the SyS-tools wiki!

This is the Home page of the wiki. Navigate to other pages by clicking on the page links in the box labeled *Pages* on the right.

# Creating a data set with binned syndromes 

Before analyzing syndrome trends, we first need a data set with field(s) listing the syndromes for the patient visit record.

Thus, the focus of this page will be on taking a starter data set (with chief complaint and diagnosis code fields) and applying custom syndrome definitions to transform the data set into one that gives information about the syndromes associated with the visit record.

The data will we work is almost entirely simulated (i.e. fake). No HIPAA rules were injured or killed in the making of this wiki.

We will make use of four modularized R scripts with specific tasks. These scripts are available in the [data](https://github.com/haroldgil/SyS-tools/tree/master/data) folder.

* 1 - Download necessary packages.R
* 2 - Load and alter simulated dataset.R
* 3 - Define syndrome definitions.R
* 4 - Apply syndrome definitions.R

The script [1 - Download necessary packages.R](https://github.com/haroldgil/SyS-tools/blob/master/data/1%20-%20Download%20necessary%20packages.R)

    ## Download and install necessary packages if you don't already have them----

    if("dplyr" %in% rownames(installed.packages()) == FALSE) {install.packages("dplyr", repos='http://cran.us.r-    project.org')};
    if("stringr" %in% rownames(installed.packages()) == FALSE) {install.packages("stringr", repos='http://cran.us.r- project.org')};
    if("magrittr" %in% rownames(installed.packages()) == FALSE) {install.packages("magrittr", repos='http://cran.us.r-project.org')};
    if("quantmod" %in% rownames(installed.packages()) == FALSE) {install.packages("quantmod", repos='http://cran.us.r-project.org')};
    if("shiny" %in% rownames(installed.packages()) == FALSE) {install.packages("shiny", repos='http://cran.us.r-project.org')};
    if("shinydashboard" %in% rownames(installed.packages()) == FALSE) {install.packages("shinydashboard", repos='http://cran.us.r-project.org')};
    if("devtools" %in% rownames(installed.packages()) == FALSE) {install.packages("devtools", repos='http://cran.us.r-project.org')};

    if("dqMonitoring" %in% rownames(installed.packages()) == FALSE) {download.file(url = "http://www.nwcphp.org/docs/dqmonitoring/dqMonitoring_1.0.tar.gz", destfile = "dqMonitoring_1.0.tar.gz");install.packages("dqMonitoring_1.0.tar.gz", repos = NULL)};

    require(devtools)
    if("rCharts" %in% rownames(installed.packages()) == FALSE) {install_github('ramnathv/rCharts')};

Next paragraph

The script [2 - Load and alter simulated dataset.R](https://github.com/haroldgil/SyS-tools/blob/master/data/2%20-%20Load%20and%20alter%20simulated%20dataset.R)

    ## Load simulated dataset and change facility names----

    # Load necessary packages
    require(dqMonitoring)
    require(dplyr)
    require(magrittr)

    # Load original simulated dataset
    data(line_lists)

    # To help change the facility names, create a cross table 
    # mapping facility names to more generic facility names
    line_lists <- rename(line_lists, Source_Temp=Source)
    unique_fac <- line_lists %>% distinct(Source_Temp)
    fac_cross_table <- data.frame(unique_fac, Source = paste("Source", LETTERS[1:9], sep=" "))

    # Merge dataset to get generic name in Source field and drop Source_Temp field
    df <- merge(line_lists, fac_cross_table, by="Source_Temp")
    df <- df %>% select(-Source_Temp)

    # Delete unnecessary objects
    remove("fac_cross_table", "line_lists", "unique_fac")

Next paragraph

The script [3 - Define syndrome definitions.R](https://github.com/haroldgil/SyS-tools/blob/master/data/3%20-%20Define%20syndrome%20definitions.R)

    ## Define syndrome definitions----

    syndef_ili <- function(chief_complaint_field, diagnosis_code_field){
  
      result_dataframe <- as.integer(
      (
        grepl("FLU", chief_complaint_field, diagnosis_code_field) 
        | 
          (
            grepl("FEVER", chief_complaint_field) 
            & grepl("COUGH|SORE THROAT", chief_complaint_field)
          )
        |
          grepl("487", diagnosis_code_field)
      )
                                      )
      return(result_dataframe)
    }

    syndef_gi <- function(chief_complaint_field){
  
      result_dataframe <- as.integer(
        (
          grepl("ABDOMINAL PAIN|VOMIT|NAUSEA|DIARRHEA", chief_complaint_field)
        )
      )
      return(result_dataframe)
    }

    syndef_resp <- function(chief_complaint_field){
  
      result_dataframe <- as.integer(
        (
          grepl("SOB|ASTHMA|COPD", chief_complaint_field)
        )
      )
      return(result_dataframe)
    }

Next paragraph

The script [4 - Apply syndrome definitions.R](https://github.com/haroldgil/SyS-tools/blob/master/data/4%20-%20Apply%20syndrome%20definitions.R)

    ## Apply the syndrome definitions----  

    df_syn_ind <- mutate(df, 
                         Syndrome.ILI = syndef_ili(Chief.Complaint, Diagnosis.Code), 
                         Syndrome.GI = syndef_gi(Chief.Complaint),
                         Syndrome.RESP = syndef_resp(Chief.Complaint)
                         )

    # Create the field Syndromes listing all the binned syndromes for each record

    df_syn_bin <- mutate(df_syn_ind, Syndromes = 
                        apply(select(df_syn_ind,contains("Syndrome")) == TRUE, 1, 
                        function(x) 
                        toupper(
                                gsub("Syndrome.", "", 
                                     paste0(names(which(x)), collapse = "," ), 
                                     ignore.case = TRUE
                                     )
                                )
                              )
                          )

Next paragraph


