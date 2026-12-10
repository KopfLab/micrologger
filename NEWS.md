# micrologger 0.7.0

## New features

* **Compare experiments**: the new **Compare** button in the experiments list switches the table to multi-selection so the data of several experiments can be viewed together (the button turns into **Single** to go back to working with one experiment). As soon as more than one experiment is selected, only the **Data** tab is available. In compare mode, nothing is plotted automatically: select all experiments of interest, then press **(Re)plot**.
* New **Experiments** plot option (compare mode only): show the experiments **side-by-side** (default, one column of panels per experiment with free scales) or **overlay** them in the same panels (switches the time axis to *duration* automatically).
* New device selection in the **Data** tab: the devices table is replaced by a dropdown menu above the plot (**Devices** for a single experiment, one menu per experiment named after it when comparing experiments) with a checkbox for each device plus **Show**/**Hide** buttons to select all/none. All devices are selected whenever an experiment is newly selected; changes take effect with the next **(Re)plot**.
* New **Label + Device** color option that colors the traces by `<Label> (<Device>)`.
* New **Show "not in use" only** checkbox in the **Devices** overview and the **Link devices** dialog to only list devices that are not used by any experiment.

## Improvements

* Selecting the first experiment automatically selects the OD variable and plots it. Switching to another experiment keeps the selected variables (those that exist in the new experiment) and the plot options, and replots right away.
* When more traces are colored than the default palette has colors, the plot switches to the standard ggplot color scale so no traces share colors. The color assigned to each trace no longer changes when zooming.
* The legend is now shown on the right by default.
* Device lists (**Devices** overview and **Link devices** dialog) are sorted alphabetically by device name.
* Default file names for plot and data downloads now start with the experiment name(s) and always use the current date and time (e.g. `My experiment_2026-12-10_11-05-03.pdf`).
* Simplified record counts (e.g. `5.75k`) in the variable selection table and the data retrieval message, which now only counts actual log records (not device snapshot values or values generated for plotting) and reports device snapshots separately.
* The device selection menus stay open until closed (X button, clicking the button again, pressing Escape, or clicking anywhere else).

## Bug fixes

* Fixed the zoom controls and the plot/data download buttons often being disabled after switching experiments.

## Breaking changes

* `ml_plot_logs()`: the `scale_color` and `scale_fill` arguments are replaced by `color_values` (a character vector of colors used when there are enough for all traces, otherwise the default ggplot color scale is used).
