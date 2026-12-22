contract(
  id = "sample_identity",
  description = "Cleaning preserves the site of every retained sample.",
  artifacts = list(
    raw = csv("rawdata/samples.csv", columns = c(
      sample_id = "character", site_id = "character"
    )),
    clean = csv("results/clean_samples.csv", columns = c(
      sample_id = "character", site_id = "character"
    ), role = "output")
  ),
  requires = list(
    raw_key = unique_key("raw", "sample_id"),
    clean_key = unique_key("clean", "sample_id"),
    raw_site = no_missing("raw", "site_id"),
    clean_site = no_missing("clean", "site_id")
  ),
  ensures = list(
    retained = subset_keys("clean", "raw", by = "sample_id"),
    site_unchanged = preserve_mapping(
      "raw", "clean", by = "sample_id", columns = "site_id"
    )
  )
)
