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
├── images/              otolith images (subfolders allowed)
├── readings/            one JSON file per reading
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
files `image_links.csv` and `readers.csv` are the exception; edits there are
rare.)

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

### Calibration

Every image is expected to contain a scale bar. The reader clicks both ends
and enters its length; measurements in mm require this. The last scale
length used is offered as the default for the next image.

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
├── mod_images.R     Shiny module: image list, navigation (Annotate sidebar)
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
