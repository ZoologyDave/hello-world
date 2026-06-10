# World Cup sweepstake randomiser
# Set up----
rm(list=ls())

setwd("/Users/eardwil/OneDrive - University of Leeds/Documents_Research/WC2026/")
# Change to wherever your "teams.csv" file is
# Get data -----
teams <- read.csv(
  "teams.csv", 
  header = TRUE)

pots <- c("disciplinary", 
          "route_one",
          "pressure_sponge",
          "negative_nellies")
people <- c("Amin", 
            "Will",
            "Andy", 
            "Dave", 
            "Asim", 
            "Biggy",
            "Mark",
            "Graham",
            "Owen",
            "Sweeny",
            "Charity"
            )

# Set up randomisation ----
set.seed(2026)

# Set up data frames for assigning  -----
general <- data.frame(
  player = rep(
    x = people, 
    length.out = length(unique(teams$group)) * length(people)
  ),
  group = rep(
    x = unique(teams$group),
    each = length(unique(people)) 
  )
)

sub <- data.frame(
  player = rep(
    x = people, 
    length.out = length(unique(pots)) * length(people)
  ),
  group = rep(
    x = unique(pots),
    each = length(unique(people))
  )
)

# Pick teams for the general pot ----
sample_general <- c()
for(i in 1:length(unique(teams$group))){
  tmp <- sample(
    x = teams[
      teams$group == unique(teams$group)[i], 
      "team"],
    size = length(people),
    replace = FALSE)
  sample_general <- c(sample_general, tmp)
}

general$team <- sample_general

general <- general[order(general$player),]

# Pick teams for the sub pots -----
sample_sub <- data.frame(
  player = NA,
  pot = NA,
  team = NA
)

for(i in 1:length(people)){
  picked <- general[
    general$player == people[i],
    "team"]
  frame <- teams[!(teams$team %in% picked),]
  sample <- c()
  for(j in 1:length(unique(teams$group))){
    sample[j] <- sample(
      x = frame[
        frame$group == unique(teams$group)[j], 
        "team"],
      size = 1
    )
  }
  out <- data.frame(
    player = rep(
      x = people[i],
      each = length(pots)
    ),
    pot = pots,
    team = sample(sample)
  )
  sample_sub <- rbind(
    sample_sub,
    out
  )
}
  
sample_sub <- sample_sub[
  !is.na(sample_sub$player),
]
