# Changelog

## pipload 1.0.0

## pipload 0.2.4

- create \[load_dlw_data\] loads data from dlw. \[find_dlw_data\] Find
  data available in DLW data board. \[load_dlw_gmd_inventory\] loads
  inventory of GMD data from DLW. \[load_dlw_gmd_log\] loads GMD log of
  GMD from DLW. \[load_gmd_valid_inv\] loads GMD validated inventory.
  \[load_gmd_valid_log\] loads GMD validation

- Fix issue with
  [`pip_read()`](https://pip-technical-team.github.io/pipload/reference/pip_read.md)
  loading the wrong version of the data.

## pipload 0.2.3

- First version of
  [`load_pip_data()`](https://pip-technical-team.github.io/pipload/reference/load_pip_data.md)
  and
  [`find_pip_data()`](https://pip-technical-team.github.io/pipload/reference/load_pip_data.md).

## pipload 0.2.2

- Add new functions to read and write data in the PIP ecosystem,
  [`pip_read()`](https://pip-technical-team.github.io/pipload/reference/pip_read.md)
  and
  [`pip_write()`](https://pip-technical-team.github.io/pipload/reference/pip_write.md)
- Implement preliminary version of
  [`load_dlw_data()`](https://pip-technical-team.github.io/pipload/reference/load_dlw_data.md)
  and
  [`find_dlw_data()`](https://pip-technical-team.github.io/pipload/reference/load_dlw_data.md),
  which are built over
  [`pip_read()`](https://pip-technical-team.github.io/pipload/reference/pip_read.md)
  and
  [`pip_write()`](https://pip-technical-team.github.io/pipload/reference/pip_write.md).
- This version requires
  [pipfun](https://pip-technical-team.github.io/pipfun) \>= 0.3.6

## pipload 0.2.1

- [`pip_load_aux()`](https://pip-technical-team.github.io/pipload/reference/pip_load_aux.md)
  now reads from branches folder and loading algorithm has been
  improved.

- parameter `file_to_load` from
  [`pip_load_aux()`](https://pip-technical-team.github.io/pipload/reference/pip_load_aux.md)
  has been softly deprecated. Parameter `filename` is the new way to
  load files whose names are not the same as the main auxiliary files.

- make sure
  [`pip_load_all_aux()`](https://pip-technical-team.github.io/pipload/reference/pip_load_all_aux.md)
  works with new structure

## pipload 0.2.0

- Use new folder structure split by DEV and PROD branches.

- Loads DEV version by default.

## pipload 0.1.24

- change `attr` to
  [`data.table::setattr`](https://rdrr.io/pkg/data.table/man/setattr.html)
- add `identity` to name of cache folder (`CACHE_SVY_DIR_PC`) in
  [`pip_create_globals()`](https://pip-technical-team.github.io/pipload/reference/pip_create_globals.md)

## pipload 0.1.23

- Add option “00” to argumetn `version` in `pip_load_aux` to get the
  most recent version from vintage folder.

## pipload 0.1.22

- Change output directory to new synced TFS dir

## pipload 0.1.21

- global `glbs$CACHE_SVY_DIR_PC` now uses sub-directories to account for
  PPP version

- Remove creation of TB output folders. They will be brought back in the
  future

## pipload 0.1.20

- improve error messages and remove TB output folders for now

## pipload 0.1.19

- add parameter `suffix` to
  [`pip_load_aux()`](https://pip-technical-team.github.io/pipload/reference/pip_load_aux.md)
  to retrieve complementary data of measures. For instance
  `pip_load_aux("ppp", suffix = "vintage")`

- Add new way to create vintage folders in
  [`pip_create_globals()`](https://pip-technical-team.github.io/pipload/reference/pip_create_globals.md)
  using the new function
  [`pip_create_vintage()`](https://pip-technical-team.github.io/pipload/reference/pip_create_vintage.md).
  **This is still work in progress**.

## pipload 0.1.18

- Add code coverage `covr`

## pipload 0.1.17

- remove deprecated messages. They will be used in the future.

## pipload 0.1.16

- fix issue with self reference in data.table when creating classed

- add pip_class tests

## pipload 0.1.15

- Change creation of pip classes in S3 mode. now, the main function is
  `as_pip`

## pipload 0.1.14

- make functions consistent with output from `suyrvey_id_to_vars()`

- modify `pip_class()` functions to make sure they always return
  data.tables

- create
  [`assign_pipclass()`](https://pip-technical-team.github.io/pipload/reference/assign_pipclass.md)
  function to make it work easily with pip classes

- create classes with structures for future development

## pipload 0.1.13

- read most recent dir in each object of list `create_dir()` inside
  [`pip_create_globals()`](https://pip-technical-team.github.io/pipload/reference/pip_create_globals.md)

- Create
  [`pip_load_dlw_inventory()`](https://pip-technical-team.github.io/pipload/reference/pip_load_dlw_inventory.md),
  [`pip_find_dlw()`](https://pip-technical-team.github.io/pipload/reference/pip_find_dlw.md),
  and
  [`pip_load_dlw()`](https://pip-technical-team.github.io/pipload/reference/pip_load_dlw.md)

- add `lifecycle` badges

## pipload 0.1.12

- Allow “all” in
  [`pip_load_all_aux()`](https://pip-technical-team.github.io/pipload/reference/pip_load_all_aux.md)

- messages for failure running into errors

## pipload 0.1.11

- add function
  [`pip_load_dlw_inventory()`](https://pip-technical-team.github.io/pipload/reference/pip_load_dlw_inventory.md)

- fix bugs with installation.

## pipload 0.1.10

- make sure `pipload` work in RS connect server.

- [`pip_create_globals()`](https://pip-technical-team.github.io/pipload/reference/pip_create_globals.md)
  vignette.

## pipload 0.1.9

- add max years for countries and aggregates in
  [`pip_create_globals()`](https://pip-technical-team.github.io/pipload/reference/pip_create_globals.md)
  this option should be moved somewhere else. Maybe the pipeline, but
  for now it is included here.

- Allow user to use `version = 0` in
  [`pip_load_aux()`](https://pip-technical-team.github.io/pipload/reference/pip_load_aux.md)
  to refer to the current version

- allow users to select output directory in
  [`pip_create_globals()`](https://pip-technical-team.github.io/pipload/reference/pip_create_globals.md)
  and vintage name.

## pipload 0.1.8

- fix issue with several version in pip_find_data

## pipload 0.1.7

- implement function
  [`pip_load_all_aux()`](https://pip-technical-team.github.io/pipload/reference/pip_load_all_aux.md)

## pipload 0.1.6

- Fix messaging in
  [`pip_load_results()`](https://pip-technical-team.github.io/pipload/reference/pip_load_results.md)
- Add function
  [`read_by_format()`](https://pip-technical-team.github.io/pipload/reference/read_by_format.md)
  to
  [`pip_load_aux()`](https://pip-technical-team.github.io/pipload/reference/pip_load_aux.md)

## pipload 0.1.5

- add `verbose` parameter

## pipload 0.1.4

- Improve messages when `root_dir` is not available
- Add function `add add_gls_to_env()` to be used by other PIP packages
- add old povcalnet paths to retrieve master file vintages.

## pipload 0.1.3

- replace global variables in .Renviron, so PIP_DATA_ROOT_FOLDER for
  PIP_ROOT_DIR

## pipload 0.1.2

- Add function
  [`pip_load_results()`](https://pip-technical-team.github.io/pipload/reference/pip_load_results.md)
  to load results from precalculated indicators

## pipload 0.1.1

- make sure we return `survey_id` properly in
  [`pip_find_data()`](https://pip-technical-team.github.io/pipload/reference/pip_find_data.md)
- replace directory paths in zzz.R for objects from
  [`pip_create_globals()`](https://pip-technical-team.github.io/pipload/reference/pip_create_globals.md)

## pipload 0.1.0

- load data with pip classes

## pipload 0.0.1

- Added a `NEWS.md` file to track changes to the package.
- Added function
  [`pip_find_cache()`](https://pip-technical-team.github.io/pipload/reference/pip_find_cache.md)
  to find cache data
- Added function
  [`pip_load_cache()`](https://pip-technical-team.github.io/pipload/reference/pip_load_cache.md)
  to load cache data
- All functions work now with tool “PC” or “TB”
