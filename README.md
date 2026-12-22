# protonibea

An R package and Shiny app for annotating images of fish otoliths and
assigning ages.

Each image is first **measured**: the scale bar, the core, the reference
radius (core to edge) and any other morphometric measurements, such as
otolith weight. Readers then mark each annulus along the reference radius or
along their own transects (straight or curved). protonibea stores
measurements and readings as data and produces:

* an **annotated image** showing where the ages were assigned;
* **tidy tables** of readings, increment measurements along each transect
  (for back-calculation), transect radii and marginal increments, and
  greyscale intensity profiles along each transect.

See [DESIGN.md](DESIGN.md) for the data model, architecture and roadmap.

## Install

You need R 4.1 or later. Install protonibea from GitHub with
[pak](https://pak.r-lib.org), which also installs everything it needs
(shiny, magick and so on):

```r
# install.packages("pak")
pak::pak("alharry/protonibea")
```

Run the same command again to update to the latest version.

Then start the app with `protonibea::run_app()`, or make a double-click
launcher on your Desktop with `protonibea::create_launcher()` (see
[Starting the app](#starting-the-app)).

## Try it

```r
library(protonibea)
run_app(example_project())
```

`example_project()` copies a small project with synthetic otolith images to a
temporary folder.

## Set up a project

```r
create_project("~/otoliths/my-study")
```

This creates:

```
my-study/
├── metadata.csv      one row per fish: fish_id (required), species, length_mm, ...
├── readers.csv       reader_id, name
├── image_links.csv   which fish and otolith each image shows (filled in by the app)
├── image_flags.csv   poor photos flagged for retaking (written by the app)
├── images/           otolith images (subfolders allowed), or keep them elsewhere
├── readings/         one JSON file per reading (written by the app)
└── exports/          tables and annotated images
```

1. Add your fish metadata: fill in `metadata.csv`, or once the app is
   running, use **Import metadata…** on the Link tab to bring in a CSV such
   as a database export. **A fish must be in the metadata
   before its otoliths can be aged.** Besides `fish_id`, any columns are
   kept; species, length and date are recognised under common names (e.g.
   `scientific_name`, `TL`/`FL`, `date`) as well as `species`, `length_mm`
   and `capture_date`.
2. Point the project at your images: on the Project tab, **Images: change**
   and choose the folder they're in (sub-folders are included). The app only
   reads images, so they can stay where they are; there's no need to copy
   large image folders. If the images folder sits near the project (e.g. both
   on OneDrive), the path is stored relative to the project and works on
   every computer; if another computer sees it somewhere else, use
   **Find it…** there. Or, for a self-contained project, copy them into
   `images/`. New images are noticed whenever you switch tab (or press
   **Reload**).
   From R: `set_images_folder(p, "~/OneDrive/otolith-photos/barra")`.
3. Run `run_app("~/otoliths/my-study")`. Next time, `run_app()` reopens the
   last project and reader.

## Starting the app

From R, `run_app()` opens the app on the Project tab with the project used
last; `run_app("path/to/project", reader = "R1")` opens a particular project
and reader.

To start it without opening R, make a double-click launcher on the Desktop:

```r
protonibea::create_launcher()
# or for a particular project and reader, at a fixed address
protonibea::create_launcher(project = "~/otoliths/my-study", reader = "R1", port = 7788)
```

This writes `protonibea.command` on macOS (it opens a Terminal window, which
you can ignore) or `protonibea.bat` on Windows. Stop the app with **Quit**.
The launcher uses the copy of R that made it, so make it again after
upgrading R.

## The Project tab

The app opens on the **Project** tab. **Open project…** and **New project…**
show a folder browser inside the app (project folders are marked), or you can
type a path under *Or type a folder path*. Then choose
your name as reader, and see an overview: counts of fish, images and
readings, progress by reader and data checks (such as images not yet linked
to a fish). **Start annotating** takes you to the Annotate tab.

With no project open, **Try the example project** opens a temporary copy of
the example.

## Linking images to fish (the Link tab)

Every image must be linked to a fish in `metadata.csv` before it can be
annotated; only linked images appear on the Annotate tab. On the **Link** tab:

- The image list shows images **Not linked**, **Problems** (linked to a fish
  that is not in the metadata, or a linked image that has gone missing), or
  **All**. Choose an image to preview it.
- Pick the fish (search by ID, species, length or date), the otolith and the
  preparation, then **Link image**. For an image that is already linked,
  change any of these and press **Save changes** (it is only enabled when
  something has changed). For an image that isn't linked yet, the
  form starts from what the file name suggests. After linking, the next
  unlinked image is selected.
- **Suggest links from file names…** finds fish IDs (and `left`/`right`,
  `whole`/`section`) in file names such as `F001_L_section.jpg` and lists
  suggested links; untick any that are wrong and press **Link**. Names
  needn't match the metadata exactly: separators and leading zeros are
  ignored and `BA`/`BAR` prefixes match, so `BA24061201_2.tif` is suggested
  for fish `BA240612-1` (marked "Close match" for you to check). Choose
  whether images are whole or sectioned when the name doesn't say; the
  choice is kept with the project.
- Click a fish in the fish table to list its images.

- **Import metadata…** replaces `metadata.csv` with a CSV you choose, such
  as an export from the database. You see the number of fish, the columns
  and any linked images whose fish is missing before anything changes; the
  old file is kept in `metadata_backups/`. The browser remembers the last
  folder you imported from.

Relinking an image that already has readings updates those readings too.
Images with readings can't be unlinked; relink them instead. Fish records
are never edited in the app: import a new file, or change `metadata.csv`
and press **Reload**.

## Species (the Species tab)

One page per species, with its names, preparation (sectioned or whole),
where the reference radius runs, and its **default measurements**: what is
measured, the reference radius, which are required and where to place each
one. Built in: barramundi (*Lates calcarifer*), threadfin salmon
(*Polydactylus macrochir*) and bluenose salmon (*Eleutheronema
tetradactylum*), each with a starter list to check and edit.

- A project's species is guessed from the metadata (`species`,
  `scientific_name` or common-name columns) when it is opened; change it
  with **Use for this project**.
- A project copies its species' list the first time it is measured and
  keeps its own copy. When you edit the species' list, the open project
  follows it if it was still using the species' list unchanged; if it has
  its own adjustments, it is left alone and you're offered **Use the new
  defaults here** (or use **reset to species defaults** on the Measure tab
  later). Other projects keep their lists until they're reset.
- Edits are saved in a **shared species folder** that you choose once per
  computer, ideally one the whole team can reach (e.g. on OneDrive). A
  species there replaces the built-in one with the same name, and app
  updates never overwrite it; **go back to the built-in version** deletes
  the edited copy. **New…** adds a species.

Each species can have labelled example images showing where to take its
measurements (bluenose salmon has one so far). Ageing protocols will follow.

## Measuring an otolith (the Measure tab)

An image must be measured before it can be annotated. Measuring needs no
ageing experience, so it is a good first job for new staff.

1. A project is one species, and the same measurements are taken on every
   otolith in it. If the project's species is set (see the Species tab), its
   default measurements are used. Otherwise click **Choose measurements…**
   and tick them from a list of common otolith measurements (sectioned:
   ventral, dorsal, sulcus, proximal and distal radius, section height and
   width; whole: posterior and anterior radius, otolith length and width,
   antirostrum length; any: otolith weight and thickness), or add your own
   (radius, straight line, curved line or typed value). Choose one radius as
   the **reference radius** and any others that are required. Change the
   project's list any time with **Adjust…**; when it differs from the
   species' defaults you can **reset to species defaults** or **save as
   species defaults**.
2. **Scale bar** (`s`): click both ends of the scale bar and enter its length
   in mm.
3. **Core** (`c`): click the core.
4. **Measure** (`m`): choose a measurement in the list and click on the
   image. A radius needs one click (the edge; it runs from the core), a
   straight line two, a curved line one per point (finish with **Enter**).
   The next measurement not yet taken is chosen for you.
5. Type values such as otolith weight, tick any problems with the otolith
   (chipped, broken, section misses the core, ...) and add comments.

Click a row in the measurement list to take it, or **×** to delete it from
the image; **Clear image** deletes everything. `z` (Undo) brings deletions
back.

### Plot and checks

Below the image, **Plot** shows any measurement against any numeric fish
column (e.g. ventral radius against TL, otolith weight against weight;
tick **Log scales** for power curves such as weight). A line is fitted with
a 95% prediction band; points outside it are circled, named and listed, and
the current image has a black ring, so each new measurement is seen
against everything measured so far. Colour points by sex, otolith or
another column with a few categories. Click a point (or a name) to open
that image.

**Checks** lists images whose calibration (px per mm) is unlike every other
image's (a mistyped scale-bar length or misplaced scale point), left and
right otoliths of the same fish whose reference radius differs by more than
10% (often a wrong link), images missing a required measurement, and
images without a scale bar. The Project tab counts them too.

Once the scale bar, core and reference radius are done the image is ready
to annotate (**Annotate this image**). Moving the core or the radius later
updates every reading of the image. Images that already had readings start
from the first reading's scale bar and core, so only the radius is needed.

## Reading an otolith (the Annotate tab)

1. On the Project tab, choose your name in **Reader** (or **Add reader**), then
   **Start annotating**.
2. Choose an image (only measured images are listed). To change which fish it
   belongs to, click **change** next to the fish details (this opens the Link
   tab).
3. The scale bar, core and reference radius (transect **R**) come from the
   Measure tab. R is the primary transect (★) unless you choose another.
4. **Annulus** (`a`) / **Check** (`k`): click on or near a transect. Marks
   snap to the transect. You can also click the intensity profile below the
   image.
5. Where the annuli are clearer elsewhere, draw your own **Transect** (`t`)
   from the core out to the edge, with bends for a curved axis. End it with
   **Enter**, **Esc**, **Finish transect**, or by double-clicking the edge
   point; the tool then switches to Annulus. **New transect** (`n`) starts
   another one; **Make primary** chooses the one that gives the age.
6. Record edge type, readability and comments. Everything saves
   automatically.

When you are done, click **Quit** (top right). This saves anything pending
and stops the app; closing the browser tab alone leaves R running it.

Scroll to zoom, drag to pan, `f` to fit. Right-click (or shift-click) removes
the nearest mark or transect point (on Measure: the nearest measurement
point, core or scale point); `z` undoes.

For precise placement, press `l` (or the magnifier button on the toolbar) to
turn on the magnifier on both Measure and Annotate. It is a circle that
follows the mouse, showing the full-resolution photo and your marks enlarged,
with the display settings applied. Clicks land on its crosshair. Shift +
scroll wheel changes its zoom (2× to 10×, 3× to start); `l` again turns it
off.

## Exports

From the **Data & export** tab, or from R:

```r
p <- open_project("~/otoliths/my-study")
export_project(p)
```

| File | Contents |
|---|---|
| `readings.csv` | One row per reading: fish, otolith, reader, age, radius, marginal increment, edge type, readability, plus fish metadata |
| `increments.csv` | One row per mark: transect, annulus number, distance from the core and increment width (px and mm), plus fish metadata |
| `transects.csv` | One row per transect: radius, annulus count, marginal increment and ratio |
| `transect_points.csv` | Transect vertices |
| `profiles.csv` | Greyscale intensity along each transect |
| `annotated/*.jpg` | Annotated images |

All of these can be regenerated at any time from the files in `readings/`.

### Images to retake

If a photo is poor (out of focus, glare, wrong magnification...), press
**Flag image for retake** under Previous/Next on the Measure or Annotate tab,
pick a reason and add a note if you like. Flagged images stay in the list,
marked ⚑, and can still be measured and read. This is separate from the
otolith's readability and is not added to the data or the exports: flags
are kept in `image_flags.csv`, and **Download retake list CSV** on the Data
tab gives the list with each image's fish and otolith. From R:
`retake_list(p)`.

## Development

```r
devtools::load_all()
devtools::test()
run_app(example_project())
```
