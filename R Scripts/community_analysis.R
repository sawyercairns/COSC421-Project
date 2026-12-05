
library(tidyverse)
library(data.table)
library(igraph)

# --------------------------------------------------
# 1. Load and prepare data
# --------------------------------------------------

games <- read.csv(
  "../games_preprocessed.csv",
  stringsAsFactors = FALSE
)

games <- games %>%
  filter(!is.na(AppID)) %>%
  distinct(AppID, .keep_all = TRUE)

# Create a game-tag table
game_tags <- games %>%
  select(AppID, Tags) %>%
  filter(!is.na(Tags), Tags != "") %>%
  separate_rows(Tags, sep = ",") %>%
  mutate(Tags = str_trim(str_to_lower(Tags))) %>%
  filter(Tags != "") %>%
  distinct(AppID, Tags)

# --------------------------------------------------
# 2. Filter overly common tags
# --------------------------------------------------

tag_frequency <- game_tags %>%
  count(Tags, name = "Game.Count")

# Keep tags appearing in at least 2 games,
# but no more than 200 games.
max_tag_games <- 200

retained_tags <- tag_frequency %>%
  filter(
    Game.Count >= 2,
    Game.Count <= max_tag_games
  ) %>%
  pull(Tags)

game_tags <- game_tags %>%
  filter(Tags %in% retained_tags)

# --------------------------------------------------
# 3. Generate pairs of games sharing tags
# --------------------------------------------------

# Convert to data.table for efficient grouping
tag_dt <- as.data.table(game_tags)

# Number of retained tags per game
game_tag_counts <- tag_dt[
  ,
  .(Tag.Count = uniqueN(Tags)),
  by = AppID
]

# Generate game pairs separately for each tag.
# The progress message shows which tag is being processed.

tags_to_process <- unique(tag_dt$Tags)

pair_list <- vector("list", length(tags_to_process))

for (i in seq_along(tags_to_process)) {
  
  current_tag <- tags_to_process[i]
  
  current_games <- tag_dt[
    Tags == current_tag,
    unique(AppID)
  ]
  
  if (length(current_games) >= 2) {
    pairs <- t(combn(current_games, 2))
    
    pair_list[[i]] <- data.table(
      Game1 = pairs[, 1],
      Game2 = pairs[, 2]
    )
  }
  
  if (i %% 25 == 0 || i == length(tags_to_process)) {
    cat(
      "Processed", i, "of",
      length(tags_to_process), "tags\n"
    )
  }
}

# Combine and count shared tags
pair_dt <- rbindlist(pair_list, use.names = TRUE)

shared_counts <- pair_dt[
  ,
  .(Shared.Tags = .N),
  by = .(Game1, Game2)
]

# --------------------------------------------------
# 4. Calculate Jaccard similarity
# --------------------------------------------------

counts_dt <- as.data.table(game_tag_counts)

shared_counts <- merge(
  shared_counts,
  counts_dt,
  by.x = "Game1",
  by.y = "AppID"
)

setnames(
  shared_counts,
  "Tag.Count",
  "Game1.Tags"
)

shared_counts <- merge(
  shared_counts,
  counts_dt,
  by.x = "Game2",
  by.y = "AppID"
)

setnames(
  shared_counts,
  "Tag.Count",
  "Game2.Tags"
)

shared_counts[
  ,
  Jaccard := Shared.Tags /
    (Game1.Tags + Game2.Tags - Shared.Tags)
]

jaccard_threshold <- 0.15
minimum_shared_tags <- 2

final_edges <- shared_counts[
  Shared.Tags >= minimum_shared_tags &
    Jaccard >= jaccard_threshold
]

# --------------------------------------------------
# 5. Filter final edges
# --------------------------------------------------

jaccard_threshold <- 0.15
minimum_shared_tags <- 2

final_edges <- shared_counts[
  Shared.Tags >= minimum_shared_tags &
    Jaccard >= jaccard_threshold
]

cat("Final edges:", nrow(final_edges), "\n")

# --------------------------------------------------
# 6. Construct game network
# --------------------------------------------------

# Only include games that have at least one final edge
network_game_ids <- unique(c(
  final_edges$Game1,
  final_edges$Game2
))

game_lookup <- games %>%
  filter(AppID %in% network_game_ids) %>%
  transmute(
    name = as.character(AppID),
    AppID,
    GameName = Name,
    Peak.CCU,
    Positive,
    Negative
  )

network_edges <- final_edges %>%
  transmute(
    from = as.character(Game1),
    to = as.character(Game2),
    weight = Jaccard,
    Shared.Tags
  )

game_net <- graph_from_data_frame(
  network_edges,
  directed = FALSE,
  vertices = game_lookup
)

# --------------------------------------------------
# 7. Community detection and analysis
# --------------------------------------------------

weights <- E(game_net)$weight

# Louvain community detection
communities <- cluster_louvain(
  game_net,
  weights = weights
)

V(game_net)$community <- membership(communities)

community_sizes <- tibble(
  Community = membership(communities)
) %>%
  count(Community, name = "Game.Count") %>%
  arrange(desc(Game.Count))

plot.new()
# Community size distribution
ggplot(
  community_sizes,
  aes(x = reorder(
    factor(Community),
    Game.Count
  ), y = Game.Count)
) +
  geom_col() +
  scale_y_log10() +
  labs(
    title = "Community Sizes",
    subtitle = "Steam game similarity network",
    x = "Community",
    y = "Number of games (log scale)"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank()
  )

ggsave(
  "../output/community_size_distribution.png",
  width = 10,
  height = 6
)

# Largest Community
largest_community_id <- community_sizes$Community[1]

largest_community <- induced_subgraph(
  game_net,
  vids = V(game_net)[
    communities$membership == largest_community_id
  ]
) 

# Calculate Average peak concurrent users, average rating, and edge density for each community
comm_densities <- do.call(rbind, lapply(seq_along(communities), function(i) {
  sub_g <- induced_subgraph(game_net, which(membership(communities) == i))
  members = V(sub_g)
  
  mean.rating = mean(members$Positive/(members$Positive + members$Negative))
  if (is.nan(mean.rating)) {
    mean.rating = 0
  }

  community_app_ids <- as.character(members$name)

  shared_by_all_count <- game_tags %>%
    filter(as.character(AppID) %in% community_app_ids) %>%
    count(Tags, name = "Community.Game.Count") %>%
    filter(Community.Game.Count == vcount(sub_g)) %>%
    nrow()
  
  data.frame(
    "Community" = i,
    "Density" = edge_density(sub_g),
    "Average.Peak.CCU" = mean(members$Peak.CCU),
    # The Rating is the number of positive reviews over the total number of reviews
    "Average.Rating" = mean.rating,
    "Size" = community_sizes[which(community_sizes$Community == i), ]$Game.Count,
    "Tags.Shared" = shared_by_all_count,
    check.names = FALSE
  )
})) %>% arrange(desc(Size))

cat("Number of communities:", length(communities), "\n")

cat("Modularity:", modularity(communities), "\n")

cat("Largest community:", max(comm_densities$Size), "games\n")

# Show Top 10 Communities by size
print(head(comm_densities, 10))

# Show Top 10 Communities by Avg. Peak CCU
print(head(arrange(comm_densities, desc(Average.Peak.CCU)), 10))

# Show Top 10 Communities by Avg. Rating
print(head(arrange(comm_densities, desc(Average.Rating)), 10))

density_peak_ccu_model <- lm(
  log1p(Average.Peak.CCU) ~ Density,
  data = comm_densities
)

density_rating_model <- lm(
  Average.Rating ~ Density,
  data = comm_densities
)

cat("\nCommunity Density model (Peak CCU):\n")
print(summary(density_peak_ccu_model))

cat("\nCommunity Density model (Rating):\n")
print(summary(density_rating_model))

plot.new()
plot(comm_densities$Density, log1p(comm_densities$Average.Peak.CCU),
     main = "Community Density vs Ln(x+1) Average Peak CCU",
     xlab = "Community Density",
     ylab = "Ln(x+1) Average Peak CCU"
)
abline(density_peak_ccu_model, col = "blue")

plot.new()
plot(comm_densities$Density, comm_densities$Average.Rating,
     main = "Community Density vs Average Rating",
     xlab = "Community Density",
     ylab = "Average Rating"
)
abline(density_rating_model, col = "blue")

# --------------------------------------------------
# 7. Analysis of Games sharing tags across communities
# --------------------------------------------------

# Identify the community containing each networked game
game_communities <- tibble(
  AppID = as.character(V(game_net)$name),
  Community = membership(communities)
)

# Count how many communities contain each retained tag
tag_communities <- game_tags %>%
  mutate(AppID = as.character(AppID)) %>%
  inner_join(game_communities, by = "AppID") %>%
  group_by(Tags) %>%
  summarise(
    Community.Count = n_distinct(Community),
    .groups = "drop"
  )

# Measure how broadly each game's tags occur across communities
game_tag_mix <- game_tags %>%
  mutate(AppID = as.character(AppID)) %>%
  inner_join(game_communities, by = "AppID") %>%
  inner_join(tag_communities, by = "Tags") %>%
  group_by(AppID, Community) %>%
  summarise(
    Retained.Tag.Count = n(),
    Cross.Community.Tag.Count = sum(Community.Count > 1),
    Cross.Community.Tag.Ratio =
      Cross.Community.Tag.Count / Retained.Tag.Count,
    .groups = "drop"
  )

# Identify Which tags belong to which communities
tag_community_membership <- game_tags %>%
  mutate(AppID = as.character(AppID)) %>%
  inner_join(game_communities, by = "AppID") %>%
  distinct(Tags, Community)

# Calculate the number of communities each game shares tags with
game_community_shares <- game_tags %>%
  mutate(AppID = as.character(AppID)) %>%
  inner_join(game_communities, by = "AppID") %>%
  inner_join(
    tag_community_membership,
    by = "Tags",
    suffix = c(".Game", ".Tag")
  ) %>%
  filter(Community.Tag != Community.Game) %>%
  group_by(AppID) %>%
  summarise(
    Communities.Shared.Tags.With = n_distinct(Community.Tag),
    .groups = "drop"
  )

game_tag_mix <- game_tag_mix %>%
  left_join(game_community_shares, by = "AppID") %>%
  mutate(
    Communities.Shared.Tags.With =
      coalesce(Communities.Shared.Tags.With, 0L)
  )

# Add performance information for each game
game_tag_performance <- game_tag_mix %>%
  inner_join(
    games %>%
      mutate(
        AppID = as.character(AppID),
        Rating = Positive / (Positive + Negative)
      ) %>%
      select(AppID, Peak.CCU, Rating),
    by = "AppID"
  ) %>%
  mutate(Rating = ifelse(is.nan(Rating), 0, Rating))


community_peak_ccu_model_ratio <- lm(
  log1p(Peak.CCU) ~ Cross.Community.Tag.Ratio,
  data = game_tag_performance
)

community_rating_model_ratio <- lm(
  Rating ~ Cross.Community.Tag.Ratio,
  data = game_tag_performance
)

cat("\nPeak CCU model (ratio):\n")
print(summary(community_peak_ccu_model_ratio))

cat("\nRating model (ratio):\n")
print(summary(community_rating_model_ratio))

community_peak_ccu_model <- lm(
  log1p(Peak.CCU) ~ Communities.Shared.Tags.With,
  data = game_tag_performance
)

community_rating_model <- lm(
  Rating ~ Communities.Shared.Tags.With,
  data = game_tag_performance
)

cat("\nPeak CCU model (shared tags):\n")
print(summary(community_peak_ccu_model))

cat("\nRating model (shared tags):\n")
print(summary(community_rating_model))

plot.new()
plot(
  game_tag_performance$Communities.Shared.Tags.With, log1p(game_tag_performance$Peak.CCU),
  xlab = "Number of Communities Sharing Tags",
  ylab = "Ln(x+1) Peak CCU",
  main = "Community Shared Tag Count vs. Ln(x+1) Peak CCU"
)
abline(community_peak_ccu_model, col = "blue")

plot.new()
plot(
  game_tag_performance$Communities.Shared.Tags.With, game_tag_performance$Rating,
  xlab = "Number of Communities Sharing Tags",
  ylab = "Game Rating",
  main = "Community Shared Tag Count vs. Game Rating"
)
abline(community_rating_model, col = "blue")

plot.new()
plot(
  game_tag_performance$Cross.Community.Tag.Ratio, log1p(game_tag_performance$Peak.CCU),
  xlab = "Ratio of Tags Shared Between Communities",
  ylab = "Ln(x+1) Peak CCU",
  main = "Community Shared Tag Ratio vs. Ln(x+1) Peak CCU"
)
abline(community_peak_ccu_model_ratio, col = "blue")

plot.new()
plot(
  game_tag_performance$Cross.Community.Tag.Ratio, game_tag_performance$Rating,
  xlab = "Ratio of Tags Shared Between Communities",
  ylab = "Game Rating",
  main = "Community Shared Tag Ratio vs. Game Rating"
)
abline(community_rating_model_ratio, col = "blue")
