# R6 class representing a population model for the paleopop simulator

[`R6`](https://r6.r-lib.org/reference/R6Class.html) class representing a
spatially-explicit demographic-based population model. It extends the
[`poems`](https://globalecologylab.github.io/poems/reference/SimulationModel.html)
class with parameters for the
[`paleopop_simulator`](https://globalecologylab.github.io/paleopop/reference/paleopop_simulator.md).
It inherits functionality for creating a nested model, whereby a nested
template model with fixed parameters is maintained when a model is
cloned for various sampled parameters. Also provided are extensions to
the methods for checking the consistency and completeness of model
parameters.

## Super classes

[`poems::GenericClass`](https://globalecologylab.github.io/poems/reference/GenericClass.html)
-\>
[`poems::GenericModel`](https://globalecologylab.github.io/poems/reference/GenericModel.html)
-\>
[`poems::SpatialModel`](https://globalecologylab.github.io/poems/reference/SpatialModel.html)
-\>
[`poems::SimulationModel`](https://globalecologylab.github.io/poems/reference/SimulationModel.html)
-\> `PaleoPopModel`

## Public fields

- `attached`:

  A list of dynamically attached attributes (name-value pairs).

## Active bindings

- `simulation_function`:

  Name (character string) or source path of the default simulation
  function, which takes a model as an input and returns the simulation
  results.

- `model_attributes`:

  A vector of model attribute names.

- `region`:

  A
  [`Region`](https://globalecologylab.github.io/poems/reference/Region.html)
  (or inherited class) object specifying the study region.

- `coordinates`:

  Data frame (or matrix) of X-Y population coordinates (WGS84) in
  longitude (degrees West) and latitude (degrees North).

- `random_seed`:

  Number to seed the random number generation for stochasticity.

- `time_steps`:

  Number of simulation time steps.

- `years_per_step`:

  Number of years per time step.

- `populations`:

  Number of population cells.

- `initial_abundance`:

  Array (matrix) of initial abundance values at each population cell.

- `transition_rate`:

  Rate (numeric) of transition between generations at each time-step.

- `standard_deviation`:

  Standard deviation (numeric) for applying environmental stochasticity
  to transition rates.

- `compact_decomposition`:

  List containing a compact transposed (Cholesky) decomposition *matrix*
  (t_decomposition_compact_matrix) and a corresponding *map* of
  population indices (t_decomposition_compact_map), as per
  [`SpatialCorrelation`](https://globalecologylab.github.io/poems/reference/SpatialCorrelation.html)
  class attributes.

- `carrying_capacity`:

  Array (or matrix) of carrying capacity values at each population cell
  (across time).

- `density_dependence`:

  Density dependence type ("competition", "logistic", or "ceiling").

- `growth_rate_max`:

  Maximum growth rate (utilized by density dependence processes).

- `dispersal_data`:

  List of data frames of non-zero dispersal rates and indices for
  constructing a compact dispersal matrix, and optional changing rates
  over time, as per class
  [`DispersalGenerator`](https://globalecologylab.github.io/poems/reference/DispersalGenerator.html)
  *dispersal_data* attribute.

- `dispersal_target_k`:

  Target population carrying capacity threshold for density dependent
  dispersal.

- `harvest`:

  Boolean for utilizing harvesting.

- `harvest_max`:

  Proportion harvested per year (annual time scale - not generational).

- `harvest_g`:

  The "G" parameter in the harvest function.

- `harvest_z`:

  The "Z" parameter in the harvest function.

- `harvest_max_n`:

  Maximum density per grid cell.

- `human_density`:

  Matrix of human density (fraction) (\$populations rows by \$time_steps
  columns).

- `abundance_threshold`:

  Abundance threshold (that needs to be exceeded) for each population to
  persist.

- `occupancy_threshold`:

  Threshold for the number of populations occupied (that needs to be
  exceeded) for all populations to persist.

- `results_selection`:

  List of results selection from ("abundance", "ema", "extirpation",
  "harvested", "occupancy", "human_density").

- `attribute_aliases`:

  A list of alternative alias names for model attributes (form:
  `alias = "attribute"`) to be used with the set and get attributes
  methods.

- `template_model`:

  Nested template model for fixed (non-sampled) attributes for shallow
  cloning.

- `sample_attributes`:

  Vector of sample attribute names (only).

- `required_attributes`:

  Vector of required attribute names (only), i.e. those needed to run a
  simulation.

- `error_messages`:

  A vector of error messages encountered when setting model attributes.

- `warning_messages`:

  A vector of warning messages encountered when setting model
  attributes.

## Methods

### Public methods

- [`PaleoPopModel$list_consistency()`](#method-PaleoPopModel-list_consistency)

- [`PaleoPopModel$list_completeness()`](#method-PaleoPopModel-list_completeness)

- [`PaleoPopModel$clone()`](#method-PaleoPopModel-clone)

Inherited methods

- [`poems::GenericModel$get_attribute()`](https://globalecologylab.github.io/poems/reference/GenericModel.html#method-get_attribute)
- [`poems::GenericModel$get_attribute_aliases()`](https://globalecologylab.github.io/poems/reference/GenericModel.html#method-get_attribute_aliases)
- [`poems::GenericModel$implicitly_attached()`](https://globalecologylab.github.io/poems/reference/GenericModel.html#method-implicitly_attached)
- [`poems::SimulationModel$get_attribute_names()`](https://globalecologylab.github.io/poems/reference/SimulationModel.html#method-get_attribute_names)
- [`poems::SimulationModel$get_attributes()`](https://globalecologylab.github.io/poems/reference/SimulationModel.html#method-get_attributes)
- [`poems::SimulationModel$incomplete_attributes()`](https://globalecologylab.github.io/poems/reference/SimulationModel.html#method-incomplete_attributes)
- [`poems::SimulationModel$inconsistent_attributes()`](https://globalecologylab.github.io/poems/reference/SimulationModel.html#method-inconsistent_attributes)
- [`poems::SimulationModel$initialize()`](https://globalecologylab.github.io/poems/reference/SimulationModel.html#method-initialize)
- [`poems::SimulationModel$is_complete()`](https://globalecologylab.github.io/poems/reference/SimulationModel.html#method-is_complete)
- [`poems::SimulationModel$is_consistent()`](https://globalecologylab.github.io/poems/reference/SimulationModel.html#method-is_consistent)
- [`poems::SimulationModel$new_clone()`](https://globalecologylab.github.io/poems/reference/SimulationModel.html#method-new_clone)
- [`poems::SimulationModel$set_attributes()`](https://globalecologylab.github.io/poems/reference/SimulationModel.html#method-set_attributes)
- [`poems::SimulationModel$set_sample_attributes()`](https://globalecologylab.github.io/poems/reference/SimulationModel.html#method-set_sample_attributes)

------------------------------------------------------------------------

### `PaleoPopModel$list_consistency()`

Returns a boolean to indicate if (optionally selected or all) model
attributes (such as dimensions) are consistent.

#### Usage

    PaleoPopModel$list_consistency(params = NULL)

#### Arguments

- `params`:

  Optional array of parameter/attribute names.

#### Returns

List of booleans (or NAs) to indicate consistency of selected/all
attributes.

------------------------------------------------------------------------

### `PaleoPopModel$list_completeness()`

Returns a list of booleans (or NAs) for each parameter to indicate
attributes that are necessary to simulate the model have been set and
are consistent/valid.

#### Usage

    PaleoPopModel$list_completeness()

#### Returns

List of booleans (or NAs) for each parameter to indicate to indicate
completeness (and consistency).

------------------------------------------------------------------------

### `PaleoPopModel$clone()`

The objects of this class are cloneable with this method.

#### Usage

    PaleoPopModel$clone(deep = FALSE)

#### Arguments

- `deep`:

  Whether to make a deep clone.

## Examples

``` r
library(poems)
library(raster)
#> Loading required package: sp
# Ring Island example region
coordinates <- data.frame(x = rep(seq(-178.02, -178.06, -0.01), 5),
                          y = rep(seq(19.02, 19.06, 0.01), each = 5))
template_raster <- Region$new(coordinates = coordinates)$region_raster # full extent
sealevel_raster <- template_raster
template_raster[][c(7:9, 12:14, 17:19)] <- NA # make Ring Island
sealevel_raster[][c(7:9, 12:14, 17:18)] <- NA
raster_stack <- raster::stack(x = append(replicate(9, template_raster), sealevel_raster))
region <- PaleoRegion$new(template_raster = raster_stack)

# Model template
template_model <- PaleoPopModel$new(simulation_function = "paleopop_simulator", # the default
                                    region = region, years_per_step = 25, # default: 1 year
                                    time_steps = 10)
template_model$required_attributes # more requirements than the SimulationModel object in poems
#> [1] "time_steps"         "years_per_step"     "populations"       
#> [4] "initial_abundance"  "transition_rate"    "standard_deviation"
#> [7] "carrying_capacity"  "harvest"            "results_selection" 
template_model$is_complete() # the required attributes have not been filled in
#> [1] FALSE
template_model#is_consistent() # however, the attributes that are filled in are consistent
#> <PaleoPopModel>
#>   Inherits from: <SimulationModel>
#>   Public:
#>     abundance_threshold: active binding
#>     attached: list
#>     attribute_aliases: active binding
#>     carrying_capacity: active binding
#>     clone: function (deep = FALSE) 
#>     compact_decomposition: active binding
#>     coordinates: active binding
#>     density_dependence: active binding
#>     dispersal_data: active binding
#>     dispersal_target_k: active binding
#>     error_messages: active binding
#>     get_attribute: function (param) 
#>     get_attribute_aliases: function (params = NULL) 
#>     get_attribute_names: function () 
#>     get_attributes: function (params = NULL) 
#>     growth_rate_max: active binding
#>     harvest: active binding
#>     harvest_g: active binding
#>     harvest_max: active binding
#>     harvest_max_n: active binding
#>     harvest_z: active binding
#>     human_density: active binding
#>     implicitly_attached: function () 
#>     incomplete_attributes: function (include_nas = FALSE) 
#>     inconsistent_attributes: function (include_nas = FALSE) 
#>     initial_abundance: active binding
#>     initialize: function (template = NULL, required_attributes = NULL, ...) 
#>     is_complete: function () 
#>     is_consistent: function (params = NULL) 
#>     list_completeness: function () 
#>     list_consistency: function (params = NULL) 
#>     model_attributes: active binding
#>     new_clone: function (...) 
#>     object_generator: R6ClassGenerator
#>     occupancy_threshold: active binding
#>     populations: active binding
#>     random_seed: active binding
#>     region: active binding
#>     replicates: active binding
#>     required_attributes: active binding
#>     results_selection: active binding
#>     sample_attributes: active binding
#>     set_attributes: function (params = list(), ...) 
#>     set_sample_attributes: function (params = list(), ...) 
#>     simulation_function: active binding
#>     standard_deviation: active binding
#>     template_model: active binding
#>     time_steps: active binding
#>     transition_rate: active binding
#>     warning_messages: active binding
#>     years_per_step: active binding
#>   Private:
#>     .abundance_threshold: NULL
#>     .active_attributes: coordinates random_seed time_steps years_per_step popula ...
#>     .attribute_aliases: list
#>     .carrying_capacity: NULL
#>     .compact_decomposition: NULL
#>     .density_dependence: NULL
#>     .dispersal_data: NULL
#>     .dispersal_target_k: NULL
#>     .error_messages: NULL
#>     .growth_rate_max: NULL
#>     .harvest: NULL
#>     .harvest_g: NULL
#>     .harvest_max: NULL
#>     .harvest_max_n: NULL
#>     .harvest_z: NULL
#>     .human_density: NULL
#>     .implicitly_attached: NULL
#>     .initial_abundance: NULL
#>     .model_attributes: coordinates random_seed time_steps years_per_step popula ...
#>     .occupancy_threshold: NULL
#>     .populations: NULL
#>     .random_seed: NULL
#>     .region: PaleoRegion, Region, GenericClass, R6
#>     .replicates: 1
#>     .required_attributes: time_steps years_per_step populations initial_abundance  ...
#>     .results_selection: abundance
#>     .sample_attributes: NULL
#>     .simulation_function: paleopop_simulator
#>     .standard_deviation: NULL
#>     .template_model: NULL
#>     .time_steps: 10
#>     .transition_rate: NULL
#>     .warning_messages: NULL
#>     .years_per_step: 25
```
