################################
# demo_visNetwork_public.R     #
#                              #
# last updated--               #
# by: Jason Melo               #
# on: 12/31/2026               #
################################

# demo of how to leverage visNetwork package to visualize networks for infectious disease investigation
# based on this vignette by Avery Richards: https://rpubs.com/Averysaurus/contact_tracing_network_analysis
# this program visualizes an anonymous network of sexual contacts from STD case investigations

library(DBI)
library(pacman) 

pacman::p_load(
  tidyverse, # data wrangling 
  visNetwork, # network visualization
  prettydoc) # knitting

# pull in the people dataset (i.e., a list of patients/contacts from your data source)
people <- read_csv("C:/data/demo_visNetwork_people.csv")

# pull in the contact investigation relationships dataset (i.e., a list of named partners/contacts from your data source)
relationships <- read_csv("C:/data/demo_visNetwork_relationships.csv") %>% 
  rename(source_visualid=source,
         target_visualid=target)

# count source contact events
relationships %>% 
  count(source_visualid, sort = TRUE) #44 unique individuals

# the relationships dataset may show duplicates if the same sexual partners reported each other 
# let's simplify to have only single lined edges that ignore direction and duplicates
relationships2 <- as.data.frame(unique(t(apply(relationships, 1, sort)))) %>% 
  rename(source_visualid=1,target_visualid=2)

# establish nodes for cases, "sources" of contagion
source_nodes <- relationships2 %>% 
  distinct(source_visualid) %>% 
  rename(label = source_visualid)

# establish contacts nodes, or "targets"
target_nodes <- relationships2 %>% 
  distinct(target_visualid) %>% 
  rename(label = target_visualid)

# join both into tibble
ct_nodes <- full_join(source_nodes, 
                      target_nodes) %>%
  
  # make unique AnonID number for each node
  rowid_to_column("id") %>% 
  # remove missing values 
  na.omit() %>% 
  arrange(label) %>% 
  left_join(people,
            by=c("label"="AnonID")) %>% 
  mutate(color.background=ifelse(sex=="Female","lightpink","lightblue"),
         color.border=ifelse(sex=="Female","firebrick","steelblue"))

# create "edges", lines between nodes 
ct_edges <- relationships2 %>% 
  select(target_visualid, source_visualid) %>% 
  # join the sources and rename those ids as from
  left_join(ct_nodes, by = c("source_visualid" = "label")) %>% 
  rename(from = id) %>% 
  # then join the targets and rename those ids as to
  left_join(ct_nodes, by = c("target_visualid" = "label")) %>% 
  rename(to = id) %>% 
  mutate(color="steelblue")

# visualise
(diagram <- visNetwork(ct_nodes, 
           ct_edges) %>%
  # visGroups(groupname = "M", color = "#454545") %>%
  # visLegend() %>% 
  visNodes(label=ct_nodes$label,
           # color=ifelse(ct_nodes$sex=="M","red","blue"),
           shadow = list(enabled = TRUE, 
                         size = 10)) %>%
  # options for edges
  visEdges(#arrows = "to",
           width = 2, 
           hoverWidth = 8,
           smooth=F) %>%
  # other options
  # visIgraphLayout() %>% 
  visOptions(nodesIdSelection = T,
             selectedBy= list(variable="sex",multiple=T),
             highlightNearest = list(enabled = T, degree = 1, hover = T))# %>% 
  # visPhysics(stabilization = FALSE)
  )

# export the html as a self-contained file you can open/distribute
visSave(diagram,
        "C:/data/demo_visNetwork_output.html", 
        selfcontained = TRUE, background = "white")
