# CLAUDE.md

`daisychain` is an R package for AFLW (AFL Women's) data analysis and prediction. Its distinctive idea is player margin contribution: weighting player stats by their relationship to game margins (`calculate_player_margin_contribution()` in `R/player_metrics.R`). Data comes from fitzRoy; AFLW started in 2017, so seasons before that are invalid.

Commands: `devtools::document()`, `devtools::check()`, `devtools::test()`, `devtools::load_all()`. The numbered scripts in `analysis/` (`01_data_collection.R` onward, with `03b`, `04b`, `04c` variants) are meant to run in sequence. Run `ls R/` for the module list.

Related: AFL-adjacent to `C:\dev\torpverse\` (torp, TORP ratings); both use fitzRoy and similar player-impact methods. Ecosystem map: `C:\dev\ECOSYSTEM.md`.
