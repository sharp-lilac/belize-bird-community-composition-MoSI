# analysis.r

## Source code ------------------------
source("helper_scripts/data_load.r")
source("helper_scripts/theme.r")

## Set seed ------------------------
set.seed(2025)

## Define helper function ------------------------
drop_na_report <- function(x, label) {
    n_before <- nrow(x)
    x <- tidyr::drop_na(x)
    if (nrow(x) < n_before) {
        message(label, ": dropped ", n_before - nrow(x), " of ", n_before, " rows with missing values")
    }
    x
}

# Create abundance dataframe ----------------------------------
df_unique_net_opens <- df_effort %>%
    select(Station, NetNum = `Net #`, Year, Month, Day) %>%
    distinct()
df_counts <- df %>%
    filter(Code != "R" & Code != "U") %>%
    mutate(Year = as.integer(YYYY), NetNum = as.integer(`Net #`), Month = as.integer(MM), Day = as.integer(DD)) %>%
    group_by(Year, Month, Day, Station, NetNum) %>%
    summarise(Count = n(), .groups = "drop") %>%
    drop_na_report("df_counts") %>%
    right_join(df_unique_net_opens, by = c("Station", "NetNum", "Year", "Month", "Day")) %>%
    mutate(Count = replace_na(Count, 0))
df_effort_time <- df_effort %>%
    mutate(NetNum = `Net #`) %>%
    mutate(
        TimeOpened_str = if_else(is.na(TimeOpened), NA_character_, sprintf("%04d", as.integer(TimeOpened))),
        TimeClosed_str = if_else(is.na(TimeClosed), NA_character_, sprintf("%04d", as.integer(TimeClosed))),
        TimeOpened_parsed = hm(paste0(substr(TimeOpened_str, 1, 2), ":", substr(TimeOpened_str, 3, 4))),
        TimeClosed_parsed = hm(paste0(substr(TimeClosed_str, 1, 2), ":", substr(TimeClosed_str, 3, 4))),
        TimeOpen = as.numeric(TimeClosed_parsed - TimeOpened_parsed, "hours")
    ) %>%
    select(Year, Month, Day, Station, NetNum, TimeOpen) %>%
    group_by(Year, Month, Day, Station, NetNum) %>%
    summarise(Effort = sum(TimeOpen), .groups = "drop") %>%
    drop_na_report("df_effort_time")
df_abun_effort <- df_counts %>%
    left_join(df_effort_time, by = c("Year", "Month", "Day", "Station", "NetNum")) %>%
    group_by(Year, Month, Day, Station) %>%
    summarise(Effort = sum(Effort, na.rm = TRUE), Count = sum(Count, na.rm = TRUE), Nets = n_distinct(NetNum), .groups = "drop") %>%
    mutate(
        Date = as.Date(paste(Year, Month, Day, sep = "-"), format = "%Y-%m-%d"),
        Season = if_else(Month %in% c(11, 12), paste0(Year, "-", Year + 1), paste0(Year - 1, "-", Year)),
        Count_Stand = Count / Effort * 50
    ) %>%
    filter(Effort > 10) %>%
    mutate(Station = factor(Station, levels = station_levels, ordered = TRUE))

# Create abundance figure ----------------------------------
fig_abun <- ggplot(df_abun_effort, aes(x = Season, y = Count_Stand)) +
    geom_boxplot() +
    stat_summary(fun = "mean", shape = 2) +
    facet_wrap(~Station, labeller = as_labeller(station_names)) +
    theme_light() +
    labs(y = "Count per 50 Net Hours") +
    theme(axis.text.x = element_text(angle = 90, hjust = 1))
ggsave("outputs/fig_abun.jpg", fig_abun, width = 8, height = 6)

# Create effort table ----------------------------------
df_captures_by_code <- df %>%
    mutate(Year = as.integer(YYYY), NetNum = as.integer(`Net #`), Month = as.integer(MM), Day = as.integer(DD)) %>%
    filter(!is.na(NetNum)) %>%
    semi_join(df_unique_net_opens, by = c("Station", "NetNum", "Year", "Month", "Day")) %>%
    group_by(Station, Year, Month, Day) %>%
    summarise(
        `New Captures` = sum(!Code %in% c("R", "U")),
        Recaptures = sum(Code == "R"),
        Unbanded = sum(Code == "U"),
        `All Captures` = n(),
        .groups = "drop"
    )
table_effort <- df_abun_effort %>%
    mutate(Station = as.character(Station)) %>%
    select(Station, Year, Month, Day, Effort) %>%
    left_join(df_captures_by_code, by = c("Station", "Year", "Month", "Day")) %>%
    mutate(across(c(`New Captures`, Recaptures, Unbanded, `All Captures`), ~ replace_na(.x, 0))) %>%
    group_by(Station) %>%
    summarise(
        `Sampling Days` = n(),
        `Net Hours` = sum(Effort),
        across(c(`New Captures`, Recaptures, Unbanded, `All Captures`), sum),
        .groups = "drop"
    ) %>%
    arrange(factor(Station, levels = station_levels)) %>%
    bind_rows(
        summarise(., Station = "Total", across(-Station, sum))
    ) %>%
    mutate(
        `New Captures per 50 Net Hours` = round(`New Captures` / `Net Hours` * 50, 1),
        `All Captures per 50 Net Hours` = round(`All Captures` / `Net Hours` * 50, 1),
        `Net Hours` = round(`Net Hours`, 1)
    )
write.csv(table_effort, "outputs/table_effort.csv", row.names = FALSE)

# Create diversity dataframes ----------------------------------
df_species <- df %>%
    filter(Code != "R" & Code != "U") %>%
    filter(`Species Code` != "BADE" & `Species Code` != "BALO") %>%
    mutate(Year = as.integer(YYYY), NetNum = as.integer(`Net #`), Month = as.integer(MM), Day = as.integer(DD)) %>%
    group_by(Year, Month, Day, Station, `Species Code`) %>%
    summarise(Count = n(), .groups = "drop") %>%
    drop_na_report("df_species") %>%
    mutate(
        Date = as.Date(paste(Year, Month, Day, sep = "-"), format = "%Y-%m-%d"),
        Season = if_else(Month %in% c(11, 12), paste0(Year, "-", Year + 1), paste0(Year - 1, "-", Year))
    ) %>%
    select(Station, Date, Season, `Species Code`, Count) %>%
    inner_join(
        df_abun_effort %>% mutate(Station = as.character(Station)) %>% select(Station, Date, Effort),
        by = c("Station", "Date")
    ) %>%
    mutate(Count_Stand = Count / Effort * 50)
df_shannon <- df_species %>%
    group_by(Station, Date, Season) %>%
    summarise(
        Shannon = diversity(Count_Stand, index = "shannon"),
        Richness = specnumber(Count_Stand),
        Effective = exp(Shannon),
        .groups = "drop"
    ) %>%
    mutate(Station = factor(Station, levels = station_levels, ordered = TRUE))
df_shannon_long <- df_shannon %>%
    pivot_longer(cols = c("Shannon", "Richness", "Effective"), names_to = "Index", values_to = "Value") %>%
    filter(Index != "Shannon")

# Create diversity figures ----------------------------------
fig_shannon <- ggplot(df_shannon, aes(x = Date, y = Shannon)) +
    geom_point() +
    geom_smooth(method = "lm", color = palette[2]) +
    facet_wrap(~Station, labeller = as_labeller(station_names)) +
    labs(y = "Shannon Diversity Index") +
    theme_light()
ggsave("outputs/fig_shannon.jpg", fig_shannon, width = 8, height = 6)
fig_richness <- ggplot(df_shannon_long, aes(x = Date, y = Value, color = Index)) +
    geom_smooth(method = "lm") +
    labs(y = "Richness / Effective Species (from counts per 50 Net Hours)") +
    facet_wrap(~Station, labeller = as_labeller(station_names)) +
    theme_light() +
    scale_color_manual(values = palette)
ggsave("outputs/fig_richness.jpg", fig_richness, width = 9, height = 6)

# Create species list table ----------------------------------
df_species_names <- df %>%
    filter(!is.na(`Species Common Name`), !`Species Common Name` %in% c("#N/A", "NA")) %>%
    distinct(`Species Code`, .keep_all = TRUE) %>%
    select(`Species Code`, `Common Name` = `Species Common Name`, `Scientific Name` = `Species Scientific Name`)
table_species_list <- df_species %>%
    mutate(Station = factor(Station, levels = station_levels)) %>%
    group_by(`Species Code`) %>%
    summarise(
        Individuals = sum(Count),
        Stations = paste(station_names[as.character(sort(unique(Station)))], collapse = ", "),
        .groups = "drop"
    ) %>%
    left_join(df_species_names, by = "Species Code") %>%
    select(`Species Code`, `Common Name`, `Scientific Name`, Individuals, Stations) %>%
    arrange(`Species Code`)
write.csv(table_species_list, "outputs/table_species_list.csv", row.names = FALSE)

# Create dominance dataframe ----------------------------------
df_rank_all <- df_species %>%
    group_by(Station, `Species Code`) %>%
    summarise(Count = sum(Count), .groups = "drop") %>%
    group_by(Station) %>%
    arrange(Station, desc(Count)) %>%
    mutate(
        Rank = row_number(),
        RelAbund = Count / sum(Count)
    ) %>%
    mutate(Station = factor(Station, levels = station_levels, ordered = TRUE))

# Create dominance table ----------------------------------
table_rank_top5 <- df_rank_all %>%
    filter(Rank <= 5) %>%
    mutate(
        RelAbund_fmt = sprintf("%.1f%%", RelAbund * 100),
        Combo = paste0(`Species Code`, " (", RelAbund_fmt, ")")
    ) %>%
    select(Station, Rank, Combo) %>%
    pivot_wider(
        names_from = Rank,
        values_from = Combo,
        names_prefix = "Rank "
    ) %>%
    left_join(
        df_rank_all %>%
            group_by(Station) %>%
            summarise(`Total Ranks` = max(Rank, na.rm = TRUE)),
        by = "Station"
    )
write.csv(table_rank_top5, "outputs/table_ranks.csv", row.names = FALSE)

# Create top 50% dominance table ----------------------------------
# Fewest top-ranked species whose combined counts reach 50% of the station's total
table_top50 <- df_rank_all %>%
    mutate(CumRelAbund = cumsum(RelAbund), TotalSpecies = n()) %>%
    filter(lag(CumRelAbund, default = 0) < 0.5) %>%
    summarise(
        `Species in Top 50%` = n(),
        `Total Species` = first(TotalSpecies),
        `Cumulative Percent` = sprintf("%.1f%%", max(CumRelAbund) * 100),
        Species = paste(`Species Code`, collapse = ", "),
        .groups = "drop"
    ) %>%
    mutate(`Percent of Species` = sprintf("%.1f%%", `Species in Top 50%` / `Total Species` * 100)) %>%
    select(Station, `Species in Top 50%`, `Total Species`, `Percent of Species`, `Cumulative Percent`, Species)
write.csv(table_top50, "outputs/table_top50.csv", row.names = FALSE)

# Create dominance figures ----------------------------------
fig_rank <- ggplot(df_rank_all, aes(x = Rank, y = RelAbund, color = Station)) +
    geom_line(linewidth = 0.7, alpha = 0.5) +
    geom_point(size = 0.7, alpha = 0.5) +
    labs(x = "Species Rank", y = "Relative Abundance") +
    theme_light() +
    guides(color = guide_legend(override.aes = list(linewidth = 1))) +
    scale_color_manual(values = palette, labels = station_names)
ggsave("outputs/fig_rank.jpg", fig_rank, width = 8, height = 6)
fig_rank_log <- ggplot(df_rank_all, aes(x = Rank, y = RelAbund, color = Station, shape = Station, size = Station)) +
    geom_line(linewidth = 0.7, alpha = 0.8) +
    geom_point(
        data = df_rank_all %>% group_by(Station) %>% filter(Rank == min(Rank) | Rank == max(Rank)) %>% ungroup()
    ) +
    scale_shape_manual(values = station_shapes, labels = station_names) +
    scale_size_manual(values = station_sizes * 3, labels = station_names) +
    scale_y_log10(
        breaks = 10^(-4:0),
        minor_breaks = rep(1:9, each = 5) * 10^rep(-4:0, times = 9)
    ) +
    scale_x_continuous(breaks = seq(0, max(df_rank_all$Rank, na.rm = TRUE), by = 20)) +
    labs(x = "Species Rank", y = "Relative Abundance (log10)") +
    theme_classic() +
    guides(color = guide_legend(override.aes = list(linewidth = 1))) +
    scale_color_manual(values = palette, labels = station_names) +
    theme(
        panel.grid.major.y = element_line(color = "grey40", linewidth = 0.5),
        panel.grid.minor.y = element_line(color = "grey80", linewidth = 0.3),
        panel.grid.major.x = element_blank(),
        panel.grid.minor.x = element_blank()
    )
ggsave("outputs/fig_rank_log.jpg", fig_rank_log, width = 11, height = 6)

# Create iNEXT object ----------------------------------
df_clean <- df %>%
    filter(!is.na(`Species Code`), !Code %in% c("R", "U")) %>%
    filter(`Species Code` != "BADE" & `Species Code` != "BALO") %>%
    mutate(Year = as.integer(YYYY), Month = as.integer(MM), Day = as.integer(DD)) %>%
    semi_join(
        df_abun_effort %>% mutate(Station = as.character(Station)),
        by = c("Station", "Year", "Month", "Day")
    ) %>%
    group_by(Station, `Species Code`) %>%
    summarise(count = n(), .groups = "drop")
list_abundance <- df_clean %>%
    group_split(Station)
names(list_abundance) <- group_keys(group_by(df_clean, Station))$Station
list_abundance <- lapply(list_abundance, function(x) x$count)
list_inext_all <- iNEXT(list_abundance, q = 0, datatype = "abundance")
df_inext_all <- fortify(list_inext_all, type = 1)
df_inext_all$Assemblage <- factor(df_inext_all$Assemblage, levels = station_levels, ordered = TRUE)
df_observed_points <- df_inext_all %>%
    filter(Method == "Observed")
df_inext_lines <- bind_rows(
    df_inext_all %>% filter(Method != "Extrapolation") %>% mutate(Segment = "Rarefaction"),
    df_inext_all %>% filter(Method != "Rarefaction") %>% mutate(Segment = "Extrapolation")
)

# Create rarefaction figure ----------------------------------
fig_rarefaction <- ggplot(df_inext_all, aes(x = x, y = y, color = Assemblage)) +
    geom_ribbon(aes(ymin = y.lwr, ymax = y.upr, fill = Assemblage), color = NA, alpha = 0.2) +
    geom_line(
        data = df_inext_lines,
        aes(linetype = Segment, group = interaction(Assemblage, Segment)),
        linewidth = 0.5
    ) +
    geom_point(data = df_observed_points, aes(shape = Assemblage, size = Assemblage)) +
    labs(x = "Number of Individuals", y = "Species Richness", color = "Station", fill = "Station", shape = "Station", size = "Station") +
    theme_classic() +
    scale_color_manual(values = station_colors, breaks = station_levels, labels = station_names) +
    scale_fill_manual(values = station_colors, breaks = station_levels, labels = station_names) +
    scale_shape_manual(values = station_shapes, breaks = station_levels, labels = station_names) +
    scale_size_manual(values = station_sizes * 4, breaks = station_levels, labels = station_names) +
    scale_linetype_manual(values = c(Rarefaction = "solid", Extrapolation = "dashed"), breaks = c("Rarefaction", "Extrapolation"), name = NULL)
ggsave("outputs/fig_rarefaction.jpg", fig_rarefaction, width = 11, height = 6)

# Create combined rank-abundance and rarefaction figure ----------------------------------
fig_rank_rarefaction <- ggarrange(
    fig_rank_log, fig_rarefaction,
    ncol = 1, nrow = 2,
    labels = c("A", "B"),
    align = "v",
    common.legend = TRUE,
    legend = "right",
    legend.grob = get_legend(fig_rarefaction)
)
ggsave("outputs/fig_rank_rarefaction.jpg", fig_rank_rarefaction, width = 11, height = 11, bg = "white")

# Create species matrices ----------------------------------
df_effort_season <- df_abun_effort %>%
    mutate(Station = as.character(Station)) %>%
    group_by(Station, Season) %>%
    summarise(Effort = sum(Effort), .groups = "drop")
df_species_matrix_alternate <- df_species %>%
    group_by(Station, Season, `Species Code`) %>%
    summarise(Total = sum(Count), .groups = "drop") %>%
    left_join(df_effort_season, by = c("Station", "Season")) %>%
    mutate(Abundance = Total / Effort * 50) %>%
    select(Station, Season, `Species Code`, Abundance) %>%
    pivot_wider(names_from = `Species Code`, values_from = Abundance, values_fill = 0)
df_site_info <- df_species_matrix_alternate %>%
    select(Station, Season)
matrix_community <- df_species_matrix_alternate %>%
    select(-Station, -Season) %>%
    as.matrix()
rownames(matrix_community) <- paste(df_site_info$Station, df_site_info$Season)
matrix_community_trans <- sqrt(matrix_community)
dist_community <- vegdist(matrix_community_trans, method = "bray")

# Create pairwise similarity table ----------------------------------
matrix_similarity <- 1 - as.matrix(dist_community)
df_similarity_station <- as.data.frame(as.table(matrix_similarity), stringsAsFactors = FALSE) %>%
    rename(Sample1 = Var1, Sample2 = Var2, Similarity = Freq) %>%
    filter(Sample1 != Sample2) %>%
    mutate(
        Station1 = factor(df_site_info$Station[match(Sample1, rownames(matrix_similarity))], levels = station_levels),
        Station2 = factor(df_site_info$Station[match(Sample2, rownames(matrix_similarity))], levels = station_levels)
    ) %>%
    group_by(Station1, Station2) %>%
    summarise(Similarity = round(mean(Similarity), 3), .groups = "drop")
table_similarity_station <- df_similarity_station %>%
    arrange(Station2) %>%
    pivot_wider(names_from = Station2, values_from = Similarity) %>%
    arrange(Station1) %>%
    rename(Station = Station1)
write.csv(table_similarity_station, "outputs/table_similarity_stations.csv", row.names = FALSE)

# Create pairwise similarity figure ----------------------------------
df_similarity_plot <- df_similarity_station %>%
    filter(as.integer(Station1) >= as.integer(Station2)) %>%
    mutate(Station1 = factor(Station1, levels = rev(station_levels)))
fig_similarity <- ggplot(df_similarity_plot, aes(x = Station2, y = Station1, fill = Similarity)) +
    geom_tile(color = "white", linewidth = 1) +
    geom_text(
        aes(label = sprintf("%.2f", Similarity), color = Similarity > quantile(range(Similarity), 0.7)),
        size = 4.5, show.legend = FALSE
    ) +
    scale_fill_gradient(low = "#E6F2F2", high = palette[6], name = "Bray-Curtis\nsimilarity") +
    scale_color_manual(values = c(`FALSE` = "grey15", `TRUE` = "white")) +
    scale_x_discrete(labels = station_names) +
    scale_y_discrete(labels = station_names) +
    coord_equal() +
    labs(x = NULL, y = NULL) +
    theme_minimal() +
    theme(
        panel.grid = element_blank(),
        axis.text = element_text(color = "grey15"),
        axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5)
    )
ggsave("outputs/fig_similarity.jpg", fig_similarity, width = 8, height = 7)


# Create exclusive species table ----------------------------------
table_exclusive_species <- df_species %>%
    distinct(Station, `Species Code`) %>%
    group_by(`Species Code`) %>%
    filter(n() == 1) %>%
    ungroup() %>%
    group_by(Station) %>%
    summarise(`Exclusive Species` = paste(`Species Code`, collapse = ", "))
write.csv(table_exclusive_species, "outputs/table_exclusive_species.csv", row.names = FALSE)

# Run NMDS ----------------------------------
mds_nmds <- metaMDS(matrix_community_trans, distance = "bray", k = 2, trymax = 100, autotransform = FALSE)
df_nmds_sites <- as.data.frame(scores(mds_nmds, display = "sites"))
df_nmds_sites$Station <- df_site_info$Station
df_nmds_sites$Season <- df_site_info$Season
print(mds_nmds$stress)

# Create NMDS centroid means table ----------------------------------
df_nmds_sites_label <- df_nmds_sites %>%
    group_by(Station) %>%
    summarise(NMDS1 = mean(NMDS1), NMDS2 = mean(NMDS2))
write.csv(df_nmds_sites_label, "outputs/table_centroid_means.csv", row.names = FALSE)

# Create NMDS figure ----------------------------------
fig_nmds <- ggplot(df_nmds_sites, aes(x = NMDS1, y = NMDS2, color = Station, shape = Station)) +
    geom_point(aes(size = Station)) +
    stat_ellipse(aes(group = Station), linetype = 2) +
    theme_bw() +
    scale_x_continuous(breaks = seq(-1.5, 1.5, by = 0.5)) +
    scale_y_continuous(breaks = seq(-1.5, 1.5, by = 0.5)) +
    scale_color_manual(values = station_colors, breaks = station_levels, labels = station_names) +
    scale_shape_manual(values = station_shapes, breaks = station_levels, labels = station_names) +
    scale_size_manual(values = station_sizes * 3, breaks = station_levels, labels = station_names) +
    coord_equal() +
    theme(panel.grid = element_blank()) +
    labs(x = "NMDS1", y = "NMDS2")
ggsave("outputs/fig_nmds.jpg", fig_nmds, width = 8, height = 5)

# Run PERMANOVA ----------------------------------
df_site_info$Station <- as.factor(df_site_info$Station)
df_site_info$Season <- as.factor(df_site_info$Season)
permanova_community <- adonis2(
    dist_community ~ Station + Season,
    data = df_site_info,
    permutations = 9999
)
print(permanova_community)
write.csv(rownames_to_column(as.data.frame(permanova_community), "Term"), "outputs/table_permanova.csv", row.names = FALSE)

# Run beta dispersion ----------------------------------
bd_station <- betadisper(dist_community, df_site_info$Station)
print(permutest(bd_station, permutations = 9999))
TukeyHSD(bd_station)$group

# Carry out robustness checks for unequal dispersion ----------------------------------
# Perform order-independent PERMANOVA
permanova_margin <- adonis2(
    dist_community ~ Station + Season,
    data = df_site_info,
    permutations = 9999,
    by = "margin"
)
print(permanova_margin)
# Drop data deficient site and redo PERMANOVA
vec_keep_no_ct <- df_site_info$Station != "CT"
dist_no_ct <- vegdist(matrix_community_trans[vec_keep_no_ct, ], method = "bray")
df_site_info_no_ct <- droplevels(df_site_info[vec_keep_no_ct, ])
permanova_no_ct <- adonis2(dist_no_ct ~ Station + Season, data = df_site_info_no_ct, permutations = 9999, by = "margin")
print(permanova_no_ct)
print(permutest(betadisper(dist_no_ct, df_site_info_no_ct$Station), permutations = 9999))
# Redo PERMANOVA with only sites with homogenous dispersion
vec_low_disp_stations <- c("CBS2", "TPPL", "BRL1")
vec_keep_low <- df_site_info$Station %in% vec_low_disp_stations
dist_low <- vegdist(matrix_community_trans[vec_keep_low, ], method = "bray")
df_site_info_low <- droplevels(df_site_info[vec_keep_low, ])
print(permutest(betadisper(dist_low, df_site_info_low$Station), permutations = 9999))
permanova_low <- adonis2(dist_low ~ Station, data = df_site_info_low, permutations = 9999)
print(permanova_low)
# Organize robustness checks in table
fn_tidy_perm <- function(x, check) {
    rownames_to_column(as.data.frame(x), "Term") %>% mutate(Check = check, .before = 1)
}
table_robustness <- bind_rows(
    fn_tidy_perm(permanova_margin, "Marginal terms (all stations)"),
    fn_tidy_perm(permanova_no_ct, "Marginal terms (CT excluded)"),
    fn_tidy_perm(permanova_low, "Low-dispersion stations only (CBS2, TPPL, BRL1)")
)
write.csv(table_robustness, "outputs/table_permanova_robustness.csv", row.names = FALSE)
