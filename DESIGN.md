# protonibea design

protonibea is an R package and Shiny app for annotating images of fish
otoliths and assigning ages. A human reader marks the core, reading transects
and increments on each image; the app stores those annotations as data and
produces annotated images and tidy tables for ageing, precision analysis,
back-calculation and morphometrics.

This document records the agreed design so that features can be added over
time without breaking what exists.

## Principles

1. **The annotation data is the single source of truth.** Annotated images,
   measurement tables and intensity profiles are all derived from it and can
   be regenerated at any time.
2. **Logic lives in plain R functions.** Everything the app does (reading
   files, measuring, rendering, exporting, back-calculating) is an exported,
   tested function that also works from a script. The Shiny layer only
   handles interaction.
3. **One feature, one module.** Each part of the UI is a Shiny module; new
   features are added as new modules or new functions, not by growing one
   large server function.
4. **Versioned data.** Every reading file carries `schema_version`. When the
   model changes, a migration function upgrades older files on load.
5. **Runs locally.** Each user runs the app on their own computer against a
   project folder, which may be shared (e.g. through OneDrive). There are no
   logins.

## Project folder

```
my-project/
├── protonibea.json      project settings (name, schema version)
├── metadata.csv         one row per fish (the sample sheet)
├── readers.csv          the people who read otoliths
├── image_links.csv      which fish and otolith each image shows
├── image_flags.csv      images flagged as poor photos to retake (not data)
├── images/              otolith images (subfolders allowed), unless kept elsewhere
├── measurement_types.csv  the measurements taken in this project
├── readings/            one JSON file per reading
├── measurements/        one JSON file per measured image
└── exports/             generated tables and annotated images
```

`create_project()` makes this structure with template CSV files.

### Fish metadata (`metadata.csv`)

One row per fish. `fish_id` is required and must be unique. Recommended
columns: `species`, `length_mm`, `length_type` (e.g. FL, TL), `sex`,
`capture_date`, `location`. Any other columns are kept and carried into
exports. Other common names for the key fields are recognised for display
(fish lookup labels, fish details, image captions; see `fish_key_fields()`):
species from `scientific_name`, `species_long` or `common_name`; length from
`TL`, `FL` or `SL` (mm); date from `date` or `start_date`. This lets exports
from other databases be used as they are.

**A fish must exist in the metadata before its otoliths can be aged.** The
app never edits fish records: `metadata.csv` is maintained outside the app
(for example exported from the master database) and re-read with Reload.
**Import metadata** on the Link tab replaces it with a chosen CSV, after
checking it (a `fish_id` column with unique values) and showing what would
change, including linked images whose fish is missing from the new file. The
previous file is kept in `metadata_backups/`.

### Linking images to fish (the Link tab)

Every image must be linked to a fish in `metadata.csv` before it can be
annotated. **Only linked images appear on the Annotate tab**; linking is a
separate step done on the **Link** tab, which has:

- an image list with each image's status (linked, not linked, or a problem
  such as a link to a fish missing from the metadata), filterable and
  searchable;
- a preview of the selected image;
- a link form: searchable fish lookup showing that fish's metadata, otolith
  (left / right / unknown) and preparation (whole / section / other);
- **suggestions from file names**: fish IDs, `left`/`right`/`L`/`R` and
  `whole`/`section` found in file names are offered as suggested links in a
  review table; nothing is linked until the user accepts them. Fish IDs are
  matched loosely (separators and leading zeros ignored; a letter prefix
  matches a longer or shorter one, e.g. `BA`/`BAR`, keeping at least two
  letters; short all-number IDs must match exactly). Exact matches beat
  loose ones and an exact prefix beats a different one; remaining ties are
  flagged, not guessed. The preparation to assume when the name doesn't say
  is stored as `default_preparation` in `protonibea.json`;
- the fish metadata table with image and reading counts per fish.

Relinking an image that already has readings updates the `fish_id`,
`otolith` and `preparation` stored in those reading files, so exports stay
consistent. Unlinking is not allowed while an image has readings (relink it
instead).

### Data hierarchy

```
fish (metadata.csv) → otolith (left / right / unknown) → image → reading
```

`image_links.csv` records, for each image, its `fish_id`, `otolith` and
`preparation` (whole, section, other). A fish can have several images, for
example whole and sectioned, or different magnifications.

### Readers (`readers.csv`)

Columns `reader_id` and `name`. A reader picks themselves from this list in
the app (new readers can be added from the app). The app remembers the last
project and reader on each computer. Each reading records the reader, the
computer's login name and timestamps: an audit trail on an honour system,
not security.

Each reader writes only their own reading files, so several people can work
in the same shared folder without editing the same file. (The small shared
files `image_links.csv`, `image_flags.csv` and `readers.csv` are the exception; edits there are
rare.)

## Images kept outside the project

Images are often many GB and the app only reads them, so a project can point
at the folder where they already are instead of copying them into `images/`.
`protonibea.json`'s `images_folder` holds that folder, relative to the
project when the two share a parent below the drive or users folder (e.g.
`../../photos/barra` on a synced OneDrive, which then works on every
computer), otherwise as an absolute path. A computer that sees the folder at
another path keeps its own path in its settings (`images_folders`, keyed by
project), so other computers are unaffected. Without `images_folder` the
project's own `images/` is used, as before.

Image names in links, readings, measurements and flags are paths within the
images folder, so they stay valid when the project is pointed at a folder
with the same layout. A missing external folder is reported on the Project
tab (with **Find it…**, which saves a path for this computer only) and is
never recreated; a missing `images/` is recreated as before. The project
folder is no longer self-contained when images are kept elsewhere.

## Images to retake

A poor photo (out of focus, glare, wrong magnification...) can be flagged
for retaking from the image sidebar on the Measure and Annotate tabs. This is
about the image, not the otolith, so it is not readability and never goes
into readings, measurements or exports. Flags live in `image_flags.csv`
(`image`, `reason`, `note`, `flagged_by`, `flagged_at`; one row per image,
flagging again replaces the earlier flag). Flagged images stay in the lists,
marked ⚑. The Data tab shows them and downloads them as a retake list,
with each image's fish, otolith and preparation added.

## Readings

A reading is one reader's interpretation of one image, stored as
`readings/<image>__<reader>__<read_type>-<read_number>.json`.

| Field | Meaning |
|---|---|
| `schema_version` | Data model version (currently 1) |
| `image`, `fish_id`, `otolith`, `preparation` | What was read |
| `reader`, `computer_user` | Who read it |
| `read_type`, `read_number` | `standard` (phase 1); later `consensus`, `training` |
| `scale` | Two points on the scale bar, its length in mm, and the resulting pixels per mm |
| `core` | One point |
| `transects` | Named polylines starting at the core and ending at the otolith edge |
| `primary_transect` | The transect whose annulus count gives the age |
| `marks` | Increment marks: transect, type (`annulus`, `check`), distance along the transect, x, y |
| `age_override`, `age` | Age is the annulus count on the primary transect unless overridden |
| `edge_type`, `readability`, `comments` | Reader's assessment |
| `created`, `modified` | ISO 8601 timestamps |

All coordinates are image pixels, origin top-left. Marks are snapped to their
transect and stored with their distance along it, so increment widths are
measured along the reading axis even when the transect is curved.

### Calibration, core and reference radius

These belong to the image, not the reading: they are set on the Measure tab
(see below) and copied into every reading of the image
(`apply_measurement()`), so readers can't disagree about calibration. The
reference radius appears in each reading as the fixed transect `R`, which
cannot be edited or deleted in Annotate and is the primary transect unless
the reader chooses another. Changing the measurement updates saved readings
(`update_reading_measurements()`). A reading file is only created once the
reader adds something of their own.

## Outputs

* **Annotated image** for each reading (`render_annotated()`): the image with
  the scale bar, core, transects, numbered annuli and checks drawn on it, and
  a caption strip (fish, otolith, reader, age, edge, readability, date).
* **Tables** (`export_project()`), all joined to fish metadata where useful:
  * `readings.csv`: one row per reading.
  * `increments.csv`: one row per mark, with distance from the core and
    increment width in px and mm. The input to back-calculation.
  * `transects.csv`: one row per transect, with total radius, annulus count,
    marginal increment and marginal increment ratio.
  * `transect_points.csv`: transect vertices.
  * `profiles.csv`: greyscale intensity sampled along each transect.
* **Intensity profiles** are computed from the image and transect, not
  stored, so they can never be out of date. The app plots the profile of the
  selected transect beneath the image; clicking the plot places a mark.

## Reading workflow (phase 2)

* **Standard reads are blind**: a reader sees only their own marks.
* **Consensus read**: where readers disagree, a consensus read sets the final
  age.
* **Training mode**: a reader chooses a reference (another reader's reads,
  the consensus, or their own earlier reads), reads blind, then submits. The
  reference marks are then overlaid in a different colour, with the age
  difference and the offsets between marks along the transect. Training reads
  are flagged and excluded from final ages and precision statistics.
* **Precision**: APE, CV, percent agreement, age-bias plots
  (`age_precision()`, `precision_summary()`).

## Measure tab (steps 1-2 built; steps 3-4 to come)

### Purpose

Split work on an image into two steps:

1. **Measure**: calibrate the image, mark the core, and take named
   morphometric measurements (otolith radius along the reference axis,
   length, width, dorsal/ventral radius, ...), plus typed values such as
   otolith weight. No ageing knowledge needed, so junior staff can do it.
2. **Annotate**: assign annuli. Starts from the Measure step's scale, core
   and reference axis.

Measuring every otolith first builds a picture of otolith size against fish
size as you go. A live plot (e.g. radius vs fork length, otolith weight vs
weight) makes calibration mistakes, wrong links and data-entry errors stand
out straight away, which is also a good way to teach the principles behind
ageing and back-calculation.

### Sources

* Qld DPI&F (2005) *Determination of the ages of fish at Northern Fisheries
  Centre* (barramundi and Spanish mackerel). Their image-analysis macro
  records otolith radius (focus to edge along the ageing axis), each
  annulus's distance from the focus and its **proportional distance**
  (distance / radius); uses per-magnification **calibration files**; weighs
  one undamaged sagitta per fish (+/-0.001 g) to check ages against otolith
  weight; scores readability 0-5 with written criteria; records the margin
  (opaque/translucent) and assigns age n-1 when the margin is opaque at the
  usual collection time; uses an **alternative ageing axis** when the usual
  one can't be read; checks ages against length, sex, otolith weight and
  morphometrics for outliers.
* Ballagh et al. (2012) *Fish. Res.* 121-122: 63-72 (blue threadfin). A
  fixed **reference axis** (core to the furthest point of the read area) is
  measured on every otolith; where annuli are unclear along it, they are
  measured along a separate **measurement axis** and rescaled to the
  reference axis: `A_R = (R_A / M_A) * A_M`. Back-calculation used the
  body-proportional hypothesis on log FL ~ log radius (geometric mean
  regression), which fitted better than a linear FL ~ radius.
* Francis (1990) *J. Fish Biol.* 36: 883-902: use one of the proportional
  hypotheses (body or scale); the difference between them is a minimum
  measure of uncertainty.
* RFishBC (Ogle): radii digitised along a core-to-edge transect, marks
  snapped to it, edge-is-annulus option, back-calculation models.

### How the two steps fit together

```
image --- measurement (one per image): scale, core, reference axis,
      |                                named lines, values, condition
      '-- readings (one per reader):  annuli and checks on transects
```

* The **reference axis** is a straight line from the core to the edge
  along the project's standard direction (e.g. ventral side of the sulcus
  for sectioned barramundi). Its length is the otolith radius.
* In Annotate, the reference axis is offered as the first transect, so
  annuli can be marked straight onto it. Readers can still draw curved
  **measurement axes** that follow the otolith's shape (the current
  transects), or an alternative axis when the usual one is unreadable.
* Every annulus is exported with its distance along its own axis **and**
  standardised to the reference axis (Ballagh's ratio): the input to
  back-calculation. Proportional distance (distance / radius) as in the Qld
  output is exported too.
* Scale and core belong to the image and are edited only in Measure; all
  readings of an image use them, so readers can't disagree about
  calibration. Existing readings keep their own scale and core until the
  image is measured.

### Measurements

A project lists the measurements it uses (`measurements.csv`, editable in
the app): name, kind, unit, description, and whether it is required. Kinds:

* `radius`: core to edge, straight (the reference axis is one of these and
  is marked as such);
* `line`: two points (length, width, sulcus length, section height);
* `path`: polyline (curved distances);
* `value`: typed number (otolith weight in g, section thickness).

Starter sets, chosen when setting up a project and then editable (or make
your own):

* *Sectioned* (barramundi, threadfin, bluenose salmon): ventral radius
  (reference axis), dorsal radius, sulcus radius, section width (dorsal to
  ventral), otolith weight.
* *Whole*: otolith length (rostrum to postrostrum), otolith width, posterior
  radius (reference axis), otolith weight.

Outline-based measures (area, perimeter, roundness, form factor) are a later
addition (they need the outline traced or detected).

### Calibration

* Every image has a scale bar: click both ends and enter its length (as
  now). Saved per-magnification calibrations (as in the Qld protocol) are
  not needed for now.
* Pixels per mm are compared across images; an image whose value is far
  from the others (or from images of similar size) is flagged, a typical
  calibration mistake.

### Measure tab layout

* Left: image list (linked images), with ticks for images whose required
  measurements are done; filter to "not measured" / "flagged".
* Centre: the viewer with tools Scale, Core, and one button per
  measurement; a small table of this image's values in mm with the fish's
  length and weight beside them; otolith condition (whole/chipped/broken,
  section through core or not, crystalline/vaterite) and comments.
* Right or below: **plot**. Choose y (any measurement) and x (any numeric
  fish column such as FL, TL, wgt, or later age); log scales optional;
  colour by species, sex, otolith side or preparation. A fitted line with
  a prediction band; points outside the band are flagged and listed.
  Clicking a point opens that image. The current image is highlighted, so
  a new measurement is seen against everything measured so far.
* Data checks also include: missing scale, left vs right otoliths of the
  same fish disagreeing, radius larger than expected for fish length.

### Storage

`measurements/<image>.json`, one per image: schema version, image, fish_id,
otolith, preparation, scale (points, length, px per mm), core, lines (named
by measurement ID: kind and points), values (named numbers), condition,
comments, measured_by, computer_user, created, modified. One shared set per
image; the last person to change it is `measured_by`.
`measurements_table()` gives one row per image with a column per
measurement (`<id>_<unit>`); it becomes `measurements.csv` in the export
(step 3).

A project is one species, so one list of measurements applies to every
otolith in it. The list is chosen on the Measure tab from
`measurement_catalogue()` (common sectioned, whole and any-preparation
measurements, each with a description) plus the project's own
(`choose_measurement_types()`).
`measurement_types.csv` lists the project's measurements: `id`, `label`,
`kind` (`radius`, `line`, `path`, `value`), `unit`, `required`,
`reference` (exactly one radius), `description`. Removing a type keeps any
values already taken in the measurement files. A project without the file
opens the chooser with a starter set ticked (whole or sectioned, from the
linked images' preparation).

Not yet: different lists for whole and sectioned images in the same
project (one list per project for now).

### Related changes suggested by the Qld protocol

* Readability: switch to the Qld scale, 0 = not rated, 1 = very low ...
  5 = very high, with its written criteria as help text. Existing readings
  (1 = excellent ... 5 = unreadable) are converted (new = 6 - old) by a
  schema migration.
* Margin rule: record edge type (done) and later derive the final age
  from count, edge, capture date and an assumed birth date (a margin /
  birth-date rule set per species).
* Reading plan: two reads by a primary reader plus an independent read of a
  random 25%, compared with APE and age-bias plots (already planned for
  phase 2).

### Decisions

* One shared measurement set per image (not per person); `measured_by`
  and timestamps record who changed it last.
* An image must be measured (scale, core and reference radius) before it
  can be annotated, as an image must be linked before it is measured.
* Scale bar in every image; no saved calibrations for now.
* Readability moves to the Qld 0-5 scale.

### Build order

1. Measurement data model and storage; Measure tab with scale, core,
   reference radius, named lines and values, condition; measurement list
   per project with starter sets; Annotate gated on measurement and using
   the image's scale, core and reference axis; migration of existing
   readings' scale and core.
2. Plot panel with fitted line, prediction band and flagged points;
   pixels-per-mm check; data checks. **Built** (`measure_plot.R`:
   `measurement_plot_data()`, `fit_measurement()`, `scale_check()`,
   `measurement_checks()`). The fit is ordinary least squares, on log
   scales when chosen; a point is flagged when it lies outside the 95%
   prediction band of the fit to all points. One line for the whole
   project (one species per project). A calibration is flagged when it is
   within 5% of no other image's, so batches photographed at two
   magnifications are not flagged.
3. Exports: `measurements.csv`, annulus distances standardised to the
   reference axis and proportional distances; readability scale switch.
4. Later: outline morphometrics, back-calculation functions, margin and
   birth-date age rules.

## Species tab (built; ageing protocols to come)

### Purpose

One page per species with what a reader needs to know before working on
it. It starts with each species' default measurement list and notes on
preparation and where each measurement goes. Later it adds labelled example
images and the ageing protocol (margin and birth-date rules, step 4 above).
The first three species are barramundi (*Lates calcarifer*), threadfin
salmon (king threadfin, *Polydactylus macrochir*) and bluenose salmon (blue
threadfin, *Eleutheronema tetradactylum*).

### Species library

Each species is a folder named by its ID (scientific name, lower case,
underscore: `lates_calcarifer`):

```
lates_calcarifer/
|-- species.json            names, preparation, reading-axis notes
|-- measurement_types.csv   default list (same columns as a project's)
|-- examples/               labelled example images (listed in species.json)
'-- protocol.md             later: ageing protocol
```

`species.json` holds `id`, `scientific_name`, `common_name`,
`other_names` (e.g. "blue threadfin"), `preparation` (`section` or
`whole`), `axis_notes` (the standard reading direction), `notes` and
`schema_version`. In `measurement_types.csv`, `description` says where to
place each measurement on that species' otolith.

The built-in species ship in `inst/species/`. A **shared species folder**
(set once per computer, e.g. on OneDrive) holds the team's own species and
edited copies. A species in the shared folder replaces the built-in one
with the same ID, so a package update never overwrites the team's edits.
Without a shared folder the tab is read-only and asks for one before the
first edit. Good edits can be copied back into the package by hand.

Functions: `species_library()` lists species with their source (built-in
or shared), `read_species(id)`, `write_species(species)` (to the shared
folder), `species_measurement_types(id)` and `guess_species(metadata)`.

### Projects and the Measure tab

* A project records its species in `protonibea.json` (`"species":
  "lates_calcarifer"`). It is guessed from the metadata (the
  `species`/`scientific_name`/common-name columns, matched against
  scientific, common and other names) and can be set on the Project or
  Species tab.
* The project keeps its own copy of the list in `measurement_types.csv`, so
  a project still opens for someone without the shared species folder, and
  later edits to the species don't change measurements already taken.
* Editing a species' list on the Species tab updates the open project too
  when its list matched the old defaults exactly (labels and descriptions
  included); otherwise a notification offers to use the new defaults. The
  Measure tab's "Differs from the defaults" note compares wording as well,
  so label and description edits can be brought across.
* First use of the Measure tab copies the species' list and doesn't
  prompt. Without a species, the current chooser opens as now.
* The Measure tab's **Choose...** becomes **Adjust for this project**: the
  same chooser, starting from the project's list. It notes when the project
  differs from its species, with **Reset to species defaults** and **Save
  as species defaults** (to the shared folder).

### Species tab layout

* Left: the species list (common and scientific name, built-in or shared),
  with this project's species marked.
* Right: names and preparation; reading-axis notes; the measurement list
  (label, kind, unit, reference, required, where to place it) with an
  **Edit** button that opens the measurement chooser; **Use for this
  project**; labelled example images (`species_examples()`); a placeholder
  for the protocol.
* **New species** copies an existing one (or starts empty) into the shared
  folder.

### Notes on the build

* The measurement chooser is a module of its own (`mod_chooser.R`), shared
  by the Measure tab (a project's list) and the Species tab (a species'
  list). A list's own label, unit and description override the catalogue's,
  so species-specific placement notes show in the chooser.
* The project's species lives in `ctx$species`; setting it writes
  `protonibea.json` without reloading the project.
* `new_species()` copies another species' preparation and measurement list
  but not its notes.
* The shared species folder is the `species_folder` per-computer setting.

### Starting values

Threadfin salmon is sectioned, with the sectioned starter set (ventral
radius as reference, dorsal radius, section height, otolith weight) to be
checked and edited by the team.

Barramundi is sectioned (Qld protocol). Its list is the ventral radius (the
reference: core to the proximal edge along the ventral side of the sulcus
acusticus), an alternative axis, used only where annuli can't be read along
the ventral radius, and otolith weight. Dorsal radius and section height
were dropped: none of the seven barramundi ageing papers checked uses them.
Whole-otolith length, width and thickness (Stuart & McKillup 2002; McDougall
2004) are left out unless otoliths are measured before sectioning.

Bluenose salmon is read whole on the proximal surface (protocol after
Ballagh et al. 2012 and Pember 2006). Its list is the posterodorsal radius
(Ballagh's reference axis: core to the furthest point on the posterior end)
and a measurement axis, used only where annuli on the reference axis are
ambiguous, whose annulus distances are scaled to the reference axis. Its
example image (after Ballagh's Fig. 3) is made by
`data-raw/species_examples.R` from a source image kept outside the repo.

Example images are listed in `species.json` as `examples` (`file`, relative
to the species folder, and `caption`). Saving an edited copy to the shared
folder copies its images too; a copy without them falls back to the
built-in images. The Species tab embeds them as data URIs, so no file
serving is needed.

## Magnifier

A magnifier for placing points precisely, on the Measure and Annotate
viewers. It only changes the display; nothing is saved.

* A circle (about 220 px, smaller in a small window) centred on the cursor,
  which it replaces with a crosshair; clicks land at the crosshair.
* Drawn from the full-resolution image, so it shows real detail when the
  view is zoomed out, with the brightness, contrast, invert and greyscale
  settings, and the marks at the same zoom.
* 3× the current view to start; shift + scroll wheel steps through 2, 3, 4,
  6, 8 and 10×. The wheel alone still zooms the view.
* `l` or a toolbar button turns it on and off. The setting is shared by both
  tabs and kept when changing image, but not when the page is reloaded.
* Hidden while panning and when the cursor leaves the image.
* Built in `viewer.js` alone (a second pass of the mark drawing, clipped to
  the circle); R is not involved.

## Architecture

```
R/
├── project.R        project folder, metadata, readers, image links
├── reading.R        reading data model, editing, measurements, persistence, migration
├── geometry.R       polyline maths (projection, distance along)
├── profile.R        greyscale profiles along transects
├── render.R         annotated image rendering
├── export.R         tidy tables and project export
├── agreement.R      between-reader precision
├── images.R         image discovery and conversion for display
├── settings.R       per-computer settings (last project, reader)
├── mod_project.R    Shiny module: Project tab (landing page: project, reader, overview)
├── mod_link.R       Shiny module: Link tab (link images to fish)
├── measurement.R    measurement data model, measurement types, persistence
├── mod_measure.R    Shiny module: Measure tab (viewer, measurements, plot, checks)
├── measure_plot.R   plot data, fitted line and prediction band, measurement checks
├── species.R        species library: built-in and shared species, project species
├── images_folder.R  where a project's images are (own images/ or elsewhere)
├── flags.R          images flagged for retaking
├── mod_species.R    Shiny module: Species tab
├── mod_chooser.R    Shiny module: measurement chooser (Measure and Species tabs)
├── mod_images.R     Shiny module: image list, navigation (Measure and Annotate sidebars)
├── mod_annotate.R   Shiny module: viewer, tools, reading form, profile
├── mod_data.R       Shiny module: readings table and export
├── app_ui.R, app_server.R, run_app.R
inst/app/www/viewer.js   self-contained canvas viewer (zoom, pan, marks)
```

The viewer talks to R through a small message interface: R sends `image`,
`marks`, `mode` and `filter` messages; the viewer sends `_click`, `_key` and
`_image` inputs. R holds the state; the viewer only draws it.

## Phases

1. **Foundation**: project folder, readers, metadata lookup and image
   linking, viewer with scale bar, core, polyline transects and increment
   marks, profiles, JSON storage, annotated images, CSV exports.
2. **Workflow**: blind and consensus reads, training mode, precision
   statistics and age-bias plots.
3. **Analysis**: back-calculation (Dahl–Lea, Fraser–Lee, body- and
   scale-proportional hypotheses) and otolith outline morphometrics (length,
   width, area, perimeter, shape indices).
4. **Semi-automation**: increment suggestions from intensity profiles.
