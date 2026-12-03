# Wallhaven API migration

- [x] Create an isolated feature branch and record the migration plan.
- [x] Replace HTML scraping with a testable API client, encoded search parameters, explicit filters, optional API key, pagination and clear errors.
- [x] Download the API-provided image paths safely and retain content-based deduplication without scanning on system load.
- [x] Preserve and correct the CLI, document behavior and configuration, and remove obsolete scraping dependencies.
- [ ] Add offline tests, run them and verify the standalone build; attempt an opt-in live SFW smoke test if network access permits.

Preserve dated directories and existing files. Search uses the intended toplist sorting and existing search filters; random mode remains SFW. The undocumented `ai_art_filter` is not sent. A persistent hash index is deferred.
