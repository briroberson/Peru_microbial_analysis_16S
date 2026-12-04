## code to check relative abundance as per steve's request ## 

library(phyloseq)
library(dplyr)
library(purrr)

# function to calculate total reads across all samples 

abundance_summary <- function(ps, tax_rank, cutoff = 0.005) {
  
  # Agglomerate at taxonomic level
  ps_glom <- tax_glom(ps, taxrank = tax_rank)
  
  # Extract count matrix
  mat <- as(otu_table(ps_glom), "matrix")
  
  if (!taxa_are_rows(ps_glom)) {
    mat <- t(mat)
  }
  
  # Total reads per taxon
  total_reads <- rowSums(mat)
  
  # Relative abundance across all samples
  rel_abund <- total_reads / sum(total_reads)
  
  # Create dataframe
  df <- data.frame(
    Taxon = as.character(tax_table(ps_glom)[, tax_rank]),
    Total_Reads = total_reads,
    Relative_Abundance = rel_abund
  ) %>%
    mutate(
      Status = ifelse(
        Relative_Abundance >= cutoff,
        "Pass",
        "No pass"
      )
    )
  
  # Summary
  summary <- df %>%
    dplyr::group_by(Status) %>%
    dplyr::summarise(
      Number_Taxa = dplyr::n(),
      .groups = "drop"
    ) %>%
    mutate(
      Taxonomic_Level = tax_rank,
      Percent = round(Number_Taxa / sum(Number_Taxa) * 100, 2)
    )
  
  return(list(
    details = df,
    summary = summary
  ))
}

# Run at genus level
genus_05 <- abundance_summary(rep2_named_phy, "Genus")

# Run at phylum level
phylum_05 <- abundance_summary(rep2_named_phy, "Phylum")


# summary df 
abundance_summary_05 <- bind_rows(
  genus_05$summary,
  phylum_05$summary
) %>%
  dplyr::select(Taxonomic_Level, Status, Number_Taxa, Percent)

abundance_summary_05




# see which taxa pass the 0.5% threshold 
genus_pass <- genus_05$details %>%
  filter(Status == "Pass") %>%
  arrange(desc(Relative_Abundance))

phylum_pass <- phylum_05$details %>%
  filter(Status == "Pass") %>%
  arrange(desc(Relative_Abundance))

genus_pass 
phylum_pass

# see upper taxonomy for genus level 
# Extract full taxonomy table
# Convert row names in genus_pass to an ASV column
genus_pass <- genus_pass %>%
  rownames_to_column("ASV")

# Extract full taxonomy from the original phyloseq object
tax_df <- as.data.frame(tax_table(rep2_named_phy)) %>%
  rownames_to_column("ASV")

# Join using ASV IDs
genus_pass_tax <- genus_pass %>%
  left_join(tax_df, by = "ASV") %>%
  select(
    ASV, Taxon, Phylum, Class, Order, Family,
    Total_Reads, Relative_Abundance, Status
  ) %>%
  arrange(desc(Relative_Abundance)) %>%
  select(-Total_Reads)
genus_pass_tax

# phyla that dont pass: 
phylum_nopass <- phylum_05$details %>%
  filter(Status == "No pass") %>%
  arrange(desc(Relative_Abundance))
phylum_nopass






# Working with ANCOMBC results 
# run ANCOMBC tests first 

#RGM W genus 

# ============================================================
# 1. EXTRACT SIGNIFICANT TAXA
# ============================================================

sig_genera <- unique(rgmWetTSig$taxon)


# ============================================================
# 2. CREATE UNIQUE TAXONOMIC IDENTIFIERS
# ============================================================

ranks <- rank_names(rgmW_rep2_phy)

ranks_genus <- ranks[1:match("Genus", ranks)]

tax <- as.data.frame(tax_table(rgmW_rep2_phy))

tax$Genus_ANCOM <- ifelse(
  !is.na(tax$Genus) &
    tax$Genus != "Incertae_Sedis",
  tax$Genus,
  apply(tax[, ranks_genus, drop = FALSE], 1, function(x) {
    x <- x[!is.na(x) & x != ""]
    paste(gsub("\\s+", "_", x), collapse = "_")
  })
)

tax_table(rgmW_rep2_phy) <- tax_table(as.matrix(tax))


# ============================================================
# 3. AGGREGATE COUNTS TO GENUS LEVEL
# ============================================================

rgm_genus <- tax_glom(
  rgmW_rep2_phy,
  taxrank = "Genus_ANCOM",
  NArm = FALSE
)


# ============================================================
# 4. RECREATE UNIQUE IDENTIFIERS AFTER AGGREGATION
# ============================================================

tax_genus <- as.data.frame(tax_table(rgm_genus))

tax_genus$Genus_ANCOM <- ifelse(
  !is.na(tax_genus$Genus) &
    tax_genus$Genus != "Incertae_Sedis",
  tax_genus$Genus,
  apply(tax_genus[, ranks_genus, drop = FALSE], 1, function(x) {
    x <- x[!is.na(x) & x != ""]
    paste(gsub("\\s+", "_", x), collapse = "_")
  })
)

tax_table(rgm_genus) <- tax_table(as.matrix(tax_genus))


# ============================================================
# 5. CALCULATE PER-SAMPLE RELATIVE ABUNDANCE (%)
# ============================================================

rgm_genus_rel <- transform_sample_counts(
  rgm_genus,
  function(x) (x / sum(x)) * 100
)

rgm_genus_rel_df <- psmelt(rgm_genus_rel)


# ============================================================
# 6. EXTRACT SIGNIFICANT TAXA
# ============================================================

rgm_sig_abund <- rgm_genus_rel_df %>%
  filter(Genus_ANCOM %in% sig_genera)

# Check how many significant taxa matched
length(unique(rgm_sig_abund$Genus_ANCOM))

# Check for unmatched taxa
setdiff(
  sig_genera,
  unique(rgm_sig_abund$Genus_ANCOM)
)


# ============================================================
# 7. SUMMARIZE PER-SAMPLE RELATIVE ABUNDANCE
# ============================================================

rgm_sig_summary <- rgm_sig_abund %>%
  group_by(Genus_ANCOM) %>%
  summarise(
    mean_RA_across_samples = mean(Abundance, na.rm = TRUE),
    num_samples_above_05 = sum(Abundance >= 0.5),
    total_samples = n_distinct(Sample),
    percent_samples_above_05 =
      num_samples_above_05 / total_samples * 100,
    .groups = "drop"
  ) %>%
  mutate(
    mean_is_above_05 = mean_RA_across_samples >= 0.5,
  ) %>%
  arrange(desc(mean_RA_across_samples))


# ============================================================
# 8. CALCULATE POOLED RELATIVE ABUNDANCE
# ============================================================

rgm_genus_counts <- psmelt(rgm_genus)

rgm_pooled_RA <- rgm_genus_counts %>%
  group_by(Genus_ANCOM) %>%
  summarise(
    total_reads = sum(Abundance),
    .groups = "drop"
  ) %>%
  mutate(
    total_RA_across_samples_percent = (total_reads / sum(total_reads)) * 100
  ) %>%
  filter(Genus_ANCOM %in% sig_genera) %>%
  arrange(desc(total_RA_across_samples))


# ============================================================
# 9. COMBINE RESULTS
# ============================================================

rgm_sig_final <- rgm_sig_summary %>%
  left_join(
    rgm_pooled_RA,
    by = "Genus_ANCOM"
  ) %>%
  arrange(desc(total_RA_across_samples))


# View final results
rgm_sig_final


# ============================================================
# 10. SAVE RESULTS
# ============================================================

write.csv(
  rgm_sig_final,
  "RGMW_Genus_DA_taxa_05_threshold.csv",
  row.names = FALSE
)



# RGM W phyla 

# ============================================================
# 1. EXTRACT SIGNIFICANT PHYLA
# ============================================================

sig_phyla <- unique(rgmWet_phylumSig$taxon)


# ============================================================
# 2. AGGREGATE COUNTS TO PHYLUM LEVEL
# ============================================================

rgm_phylum <- tax_glom(
  rgmW_rep2_phy,
  taxrank = "Phylum",
  NArm = FALSE
)


# ============================================================
# 3. CALCULATE PER-SAMPLE RELATIVE ABUNDANCE (%)
# ============================================================

rgm_phylum_rel <- transform_sample_counts(
  rgm_phylum,
  function(x) (x / sum(x)) * 100
)

rgm_phylum_rel_df <- psmelt(rgm_phylum_rel)


# ============================================================
# 4. EXTRACT SIGNIFICANT PHYLA
# ============================================================

rgm_phylum_sig_abund <- rgm_phylum_rel_df %>%
  filter(Phylum %in% sig_phyla)


# Check how many significant phyla matched
length(unique(rgm_phylum_sig_abund$Phylum))

# Check for unmatched phyla
setdiff(
  sig_phyla,
  unique(rgm_phylum_sig_abund$Phylum)
)


# ============================================================
# 5. SUMMARIZE PER-SAMPLE RELATIVE ABUNDANCE
# ============================================================

rgm_phylum_sig_summary <- rgm_phylum_sig_abund %>%
  group_by(Phylum) %>%
  summarise(
    mean_RA_across_samples = mean(Abundance, na.rm = TRUE),
    num_samples_above_05 = sum(Abundance >= 0.5),
    total_samples = n_distinct(Sample),
    percent_samples_above_05 =
      num_samples_above_05 / total_samples * 100,
    .groups = "drop"
  ) %>%
  mutate(
    mean_is_above_05 = mean_RA_across_samples >= 0.5
  ) %>%
  arrange(desc(mean_RA_across_samples))


# ============================================================
# 6. CALCULATE POOLED RELATIVE ABUNDANCE
# ============================================================

rgm_phylum_counts <- psmelt(rgm_phylum)

rgm_phylum_pooled_RA <- rgm_phylum_counts %>%
  group_by(Phylum) %>%
  summarise(
    total_reads = sum(Abundance),
    .groups = "drop"
  ) %>%
  mutate(
    total_RA_across_samples_percent =
      (total_reads / sum(total_reads)) * 100
  ) %>%
  filter(Phylum %in% sig_phyla) %>%
  arrange(desc(total_RA_across_samples_percent))


# ============================================================
# 7. COMBINE RESULTS
# ============================================================

rgm_phylum_sig_final <- rgm_phylum_sig_summary %>%
  left_join(
    rgm_phylum_pooled_RA,
    by = "Phylum"
  ) %>%
  arrange(desc(total_RA_across_samples_percent))


# View final results
rgm_phylum_sig_final


# ============================================================
# 8. SAVE RESULTS
# ============================================================

write.csv(
  rgm_phylum_sig_final,
  "RGMW_Phylum_DA_taxa_05_threshold.csv",
  row.names = FALSE
)



# RGM Dry genus 

# ============================================================
# 1. EXTRACT SIGNIFICANT GENERA
# ============================================================

sig_genera_dry <- unique(rgmDryTSig$taxon)


# ============================================================
# 2. CREATE UNIQUE TAXONOMIC IDENTIFIERS
# ============================================================

ranks <- rank_names(rgmD_rep2_phy)

ranks_genus <- ranks[1:match("Genus", ranks)]

tax <- as.data.frame(tax_table(rgmD_rep2_phy))

tax$Genus_ANCOM <- ifelse(
  !is.na(tax$Genus) &
    tax$Genus != "Incertae_Sedis",
  tax$Genus,
  apply(tax[, ranks_genus, drop = FALSE], 1, function(x) {
    x <- x[!is.na(x) & x != ""]
    paste(gsub("\\s+", "_", x), collapse = "_")
  })
)

tax_table(rgmD_rep2_phy) <- tax_table(as.matrix(tax))


# ============================================================
# 3. AGGREGATE COUNTS TO GENUS LEVEL
# ============================================================

rgm_dry_genus <- tax_glom(
  rgmD_rep2_phy,
  taxrank = "Genus_ANCOM",
  NArm = FALSE
)


# ============================================================
# 4. RECREATE UNIQUE IDENTIFIERS AFTER AGGREGATION
# ============================================================

tax_genus <- as.data.frame(tax_table(rgm_dry_genus))

tax_genus$Genus_ANCOM <- ifelse(
  !is.na(tax_genus$Genus) &
    tax_genus$Genus != "Incertae_Sedis",
  tax_genus$Genus,
  apply(tax_genus[, ranks_genus, drop = FALSE], 1, function(x) {
    x <- x[!is.na(x) & x != ""]
    paste(gsub("\\s+", "_", x), collapse = "_")
  })
)

tax_table(rgm_dry_genus) <- tax_table(as.matrix(tax_genus))


# ============================================================
# 5. CALCULATE PER-SAMPLE RELATIVE ABUNDANCE (%)
# ============================================================

rgm_dry_genus_rel <- transform_sample_counts(
  rgm_dry_genus,
  function(x) (x / sum(x)) * 100
)

rgm_dry_genus_rel_df <- psmelt(rgm_dry_genus_rel)


# ============================================================
# 6. EXTRACT SIGNIFICANT GENERA
# ============================================================

rgm_dry_sig_abund <- rgm_dry_genus_rel_df %>%
  filter(Genus_ANCOM %in% sig_genera_dry)


# Check how many significant genera matched
length(unique(rgm_dry_sig_abund$Genus_ANCOM))

# Check for unmatched genera
setdiff(
  sig_genera_dry,
  unique(rgm_dry_sig_abund$Genus_ANCOM)
)


# ============================================================
# 7. SUMMARIZE PER-SAMPLE RELATIVE ABUNDANCE
# ============================================================

rgm_dry_sig_summary <- rgm_dry_sig_abund %>%
  group_by(Genus_ANCOM) %>%
  summarise(
    mean_RA_across_samples = mean(Abundance, na.rm = TRUE),
    num_samples_above_05 = sum(Abundance >= 0.5),
    total_samples = n_distinct(Sample),
    percent_samples_above_05 =
      num_samples_above_05 / total_samples * 100,
    .groups = "drop"
  ) %>%
  mutate(
    mean_is_above_05 = mean_RA_across_samples >= 0.5
  ) %>%
  arrange(desc(mean_RA_across_samples))


# ============================================================
# 8. CALCULATE POOLED RELATIVE ABUNDANCE
# ============================================================

rgm_dry_genus_counts <- psmelt(rgm_dry_genus)

rgm_dry_pooled_RA <- rgm_dry_genus_counts %>%
  group_by(Genus_ANCOM) %>%
  summarise(
    total_reads = sum(Abundance),
    .groups = "drop"
  ) %>%
  mutate(
    total_RA_across_samples_percent =
      (total_reads / sum(total_reads)) * 100
  ) %>%
  filter(Genus_ANCOM %in% sig_genera_dry) %>%
  arrange(desc(total_RA_across_samples_percent))


# ============================================================
# 9. COMBINE RESULTS
# ============================================================

rgm_dry_sig_final <- rgm_dry_sig_summary %>%
  left_join(
    rgm_dry_pooled_RA,
    by = "Genus_ANCOM"
  ) %>%
  arrange(desc(total_RA_across_samples_percent))


# View final results
rgm_dry_sig_final


# ============================================================
# 10. SAVE RESULTS
# ============================================================

write.csv(
  rgm_dry_sig_final,
  "RGMD_Genus_DA_taxa_05_threshold.csv",
  row.names = FALSE
)



# RGM Dry phylum 


# ============================================================
# 1. EXTRACT SIGNIFICANT PHYLA
# ============================================================

sig_phyla_dry <- unique(rgmDry_phylumSig$taxon)


# ============================================================
# 2. AGGREGATE COUNTS TO PHYLUM LEVEL
# ============================================================

rgm_dry_phylum <- tax_glom(
  rgmD_rep2_phy,
  taxrank = "Phylum",
  NArm = FALSE
)


# ============================================================
# 3. CALCULATE PER-SAMPLE RELATIVE ABUNDANCE (%)
# ============================================================

rgm_dry_phylum_rel <- transform_sample_counts(
  rgm_dry_phylum,
  function(x) (x / sum(x)) * 100
)

rgm_dry_phylum_rel_df <- psmelt(rgm_dry_phylum_rel)


# ============================================================
# 4. EXTRACT SIGNIFICANT PHYLA
# ============================================================

rgm_dry_phylum_sig_abund <- rgm_dry_phylum_rel_df %>%
  filter(Phylum %in% sig_phyla_dry)


# Check how many significant phyla matched
length(unique(rgm_dry_phylum_sig_abund$Phylum))

# Check for unmatched phyla
setdiff(
  sig_phyla_dry,
  unique(rgm_dry_phylum_sig_abund$Phylum)
)


# ============================================================
# 5. SUMMARIZE PER-SAMPLE RELATIVE ABUNDANCE
# ============================================================

rgm_dry_phylum_sig_summary <- rgm_dry_phylum_sig_abund %>%
  group_by(Phylum) %>%
  summarise(
    mean_RA_across_samples = mean(Abundance, na.rm = TRUE),
    num_samples_above_05 = sum(Abundance >= 0.5),
    total_samples = n_distinct(Sample),
    percent_samples_above_05 =
      num_samples_above_05 / total_samples * 100,
    .groups = "drop"
  ) %>%
  mutate(
    mean_is_above_05 = mean_RA_across_samples >= 0.5
  ) %>%
  arrange(desc(mean_RA_across_samples))


# ============================================================
# 6. CALCULATE POOLED RELATIVE ABUNDANCE
# ============================================================

rgm_dry_phylum_counts <- psmelt(rgm_dry_phylum)

rgm_dry_phylum_pooled_RA <- rgm_dry_phylum_counts %>%
  group_by(Phylum) %>%
  summarise(
    total_reads = sum(Abundance),
    .groups = "drop"
  ) %>%
  mutate(
    total_RA_across_samples_percent =
      (total_reads / sum(total_reads)) * 100
  ) %>%
  filter(Phylum %in% sig_phyla_dry) %>%
  arrange(desc(total_RA_across_samples_percent))


# ============================================================
# 7. COMBINE RESULTS
# ============================================================

rgm_dry_phylum_sig_final <- rgm_dry_phylum_sig_summary %>%
  left_join(
    rgm_dry_phylum_pooled_RA,
    by = "Phylum"
  ) %>%
  arrange(desc(total_RA_across_samples_percent))


# View final results
rgm_dry_phylum_sig_final


# ============================================================
# 8. SAVE RESULTS
# ============================================================

write.csv(
  rgm_dry_phylum_sig_final,
  "RGMD_Phylum_DA_taxa_05_threshold.csv",
  row.names = FALSE
)





















