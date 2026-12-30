## Packages shared across scripts
# Script-specific packages (boral, mapping) are loaded in the scripts that need them

# Wrangling
library(readxl)
library(magrittr)
library(tidyverse)

# Plotting
library(grid)
library(patchwork)

# Modelling
library(brms)        # for fitting models in Stan (requires cmdstanr + CmdStan)
library(rstan)       # for chain diagnostics
library(bayesplot)
library(posterior)   # for summarise_draws
library(emmeans)     # for marginal means
library(DHARMa)      # for residual diagnostics
library(modelr)      # for seq_range
library(tidybayes)
