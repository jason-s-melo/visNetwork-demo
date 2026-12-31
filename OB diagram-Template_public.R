# description: diagramming an outbreak (OB) network (THIS VERSION IS GENERALIZED FOR PUBLIC USE)
# by: Jason Melo
# last updated: 01/22/2026
# NOTE: This program assumed case-contact relationships are stored in an Excel field linelist by a disease investigator
#       The code could be further optimized if all contact tracing data is stored in the surveillance database

# specify index case details here
index_name   = "FIRSTNAME LASTNAME"
index_ID     = "99999999"
index_gender = "GENDER"
index_age    = "AGE"

# libraries
library(pacman) # allows to read multiple R packages at once
pacman::p_load(
  DBI, # for connecting to surveillance database backend
  readxl, # to read excel docs
  tidyverse, # data wrangling 
  visNetwork) # network visualization

# connection (this template assumes a MS SQL Server backend)
con <- DBI::dbConnect(odbc::odbc(),
                         Driver="SQL Server",
                         Server="[SERVER NAME]",
                         Database="[DATABASE NAME]",
                         # UID="DO NOT NEED FOR WINDOWS AUTH",
                         # PWD="DO NOT NEED FOR WINDOWS AUTH",
                         Port=1433)

# pull all contacts related to index case to create XLSX relationships template doc
# NOTE: the variable names and data pulled will vary based on your data collection system
OB_contacts <- DBI::dbGetQuery(con,"
SELECT DISTINCT
  INDEX_CASE_ID
, INDEX_LAST_NAME
, INDEX_FIRST_NAME
, CONTACT_CASE_ID
, LAST_NAME
, FIRST_NAME
, AGE
, GENDER_IDENTITY
, DISEASE_CLASSIFICATION --varies by disease (e.g., confirmed/probable or active/recovered etc.)
, LAST_DIAGNOSIS_DATE
, DIAGNOSIS_DISPOSITION
, SPECIFY_OTHER_DISPOSITION

FROM CASE_REGISTRY cr
INNER JOIN CONTACTS ct on ct.INDEX_CASE_ID = cr.INDEX_CASE_ID

WHERE cs.CASE_ID in ([index_ID])
") # ^this last line is where you should specify the index case ID(s) for the specific OB

# only run the following line of code when you first start an OB mapping project or when you know you need to add new contacts
write_csv(OB_contacts %>% 
            select(source=INDEX_CASE_ID,
                   source_FN=INDEX_FIRST_NAME,
                   source_LN=INDEX_LAST_NAME,
                   contact=CONTACT_CASE_ID,
                   contact_FN=FIRST_NAME,
                   contact_LN=LAST_NAME),
          "OB_contacts_99999999.csv")

#######################################################
# AT THIS POINT YOU WILL NEED TO USE THIS LINELIST TO #
# CREATE (or update) THE EXCEL SHEET OF RELATIONSHIPS #
#######################################################

# pull in excel linelist of detailed information from the disease control investigation
relationships <- read_xlsx("OB_contacts_99999999.xlsx") %>% 
  # fill down source for missing rows
  fill(source,source_FN,source_LN)

# QA check -- confirm all contacts are in the Excel doc 
  # if there are any missing (returns NA in "In_XLSX"), you need to add how they're linked to the OB in the Excel doc
full_join(
  data.frame(In_Registry=as.numeric(sort(union(OB_contacts$INDEX_CASE_ID,OB_contacts$CONTACT_CASE_ID)))),
  data.frame(Match_ID=sort(union(relationships$source,relationships$contact)),
             In_XLSX="Yes"),
  by=c("In_Registry"="Match_ID")
) %>% arrange(In_XLSX)

# count source contact events
relationships %>% 
  count(source, sort = TRUE) 
  # this shows each individual in the network and how many contacts they have 

# simplify to have only single lined edges that ignore direction
  # this also simplifies so that as long as you record the relationship in 1 direction in Excel, it will be captured
relationships2 <- relationships %>% 
  select(source,contact) %>% # need to filter down only to the ID columns
  apply(1,sort) %>%          
  t() %>% 
  unique() %>%               # finds unique pairings
  as.data.frame() %>% 
  rename(source=1,contact=2)

# establish nodes for each individual who is a possible "source" or at least more central to the OB
source_nodes <- relationships2 %>% 
  distinct(source) %>% 
  rename(label = source)

# establish target nodes, or "contacts" who are more on the periphery of the OB 
contact_nodes <- relationships2 %>% 
  distinct(contact) %>% 
  rename(label = contact)

# join both into tibble
ct_nodes <- union(source_nodes, 
                  contact_nodes) %>%
  
  # make unique id number for each node
  rowid_to_column("id") %>% 
  # remove missing values 
  na.omit() %>% 
  arrange(label) %>% 
  left_join(OB_contacts %>% mutate(CONTACT_CASE_ID=as.numeric(CONTACT_CASE_ID)),
            by=c("label"="CONT_CASE_ID")) %>% 
  mutate(Name=paste0(FIRST_NAME," ",LAST_NAME," (",AGE,")"),
         # clean up data for index case 
         Name=                     ifelse(label==index_ID,paste0(index_name," (",index_age,")"),Name),
         DISEASE_CLASSIFICATION=   ifelse(label==index_ID,"3",DISEASE_CLASSIFICATION),
         GENDER_IDENTITY=          ifelse(label==index_ID,index_gender,GENDER_IDENTITY),
         DIAGNOSIS_DISPOSITION=    ifelse(label==index_ID,"Index Case",DIAGNOSIS_DISPOSITION),
         # turn NA into TBD for dispo
         DIAGNOSIS_DISPOSITION=    ifelse(is.na(DIAGNOSIS_DISPOSITION),"Pending Disposition",DIAGNOSIS_DISPOSITION)
         ) %>% 
  rename(label2=label,
         label=Name) 

# create "edges", lines between nodes 
ct_edges <- relationships2 %>% 
  select(contact, source) %>% 
  # join the sources and rename those ids as from
  left_join(ct_nodes, by = c("source" = "label2")) %>% 
  rename(from = id) %>% 
  # then join the targets and rename those ids as to
  left_join(ct_nodes, by = c("contact" = "label2")) %>% 
  rename(to = id) %>% 
  mutate(color="steelblue")

# define node groupings
ct_nodes <- ct_nodes %>% 
  mutate(
    DISEASE_CLASSIFICATION=case_when(
      DISEASE_CLASSIFICATION=="UNK" ~ "?",
    is.na(DISEASE_CLASSIFICATION) ~ "?",
    T ~ DISEASE_CLASSIFICATION
  ),
  color.background=case_when(
    DISEASE_CLASSIFICATION=="1" ~ "red",
    DISEASE_CLASSIFICATION=="2" ~ "orange",
    DISEASE_CLASSIFICATION=="3" ~ "skyblue",
    DISEASE_CLASSIFICATION=="4" ~ "purple",
    DISEASE_CLASSIFICATION=="?" ~ "gray",
    T ~ NA
  ),
  GENDER_IDENTITY=ifelse(is.na(GENDER_IDENTITY),"?",GENDER_IDENTITY),
  shape=case_when(
    GENDER_IDENTITY=="Female" ~ "dot",
    GENDER_IDENTITY=="Male" ~ "square",
    T ~ "triangle"
  ),
  groupname=paste0("Status=",DISEASE_CLASSIFICATION,", ",GENDER_IDENTITY))

# define legend
lnodes <- data.frame(label = c("Males", "Females","Unknown", "Needs Testing","Suspect","Confirmed","Probable","Unknown"), 
                     shape = c("square","dot",    "triangle","dot", "dot", "dot", "dot", "dot"), 
                     color = c("gray","gray","gray","skyblue","orange","red","purple","gray")) 

# visualise
visNetwork(ct_nodes %>% 
             #define order you want legend to populate
             arrange(label) %>% 
             rename(`Disease Class`=DISEASE_CLASSIFICATION,
                    `Disposition Status`=DIAGNOSIS_DISPOSITION), 
           ct_edges) %>%

  visNodes(label=ct_nodes$label,
           shadow = list(enabled = TRUE, 
                         size = 10)) %>%
  # options for edges
  visEdges(#arrows = "to",
    width = 2, 
    hoverWidth = 8,
    smooth=T) %>%
  # other options
  visOptions(nodesIdSelection = T,
             selectedBy= list(variable="Disposition Status",multiple=T),
             highlightNearest = list(enabled = T, degree = 1, hover = T)) %>% 
  visLegend(ncol=2,
            useGroups = F,
            addNodes=lnodes,
            position="left")

# you can always look at the full dataset by calling the nodes table
View(ct_nodes)
