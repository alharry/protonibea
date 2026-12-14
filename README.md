# protonibea

An R package and Shiny app for annotating images of fish otoliths and
assigning ages.

A reader marks the scale bar, the core, one or more reading transects
(straight or curved) and each annulus on an image. protonibea stores every
reading as data and produces:

* an **annotated image** showing where the ages were assigned;
* **tidy tables** of readings, increment measurements along each transect
  (for back-calculation), transect radii and marginal increments, and
  greyscale intensity profiles along each transect.

See [DESIGN.md](DESIGN.md) for the data model, architecture and roadmap.

## Install

```r
# install.packages("remotes")
remotes::install_github("alharry/protonibea")
```

protonibea uses the `magick` package to read images, draw annotated images
and display TIFF files.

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
├── images/           put otolith images here (subfolders allowed)
├── readings/         one JSON file per reading (written by the app)
└── exports/          tables and annotated images
```

1. Fill in `metadata.csv` with your fish. **A fish must be in the metadata
   before its otoliths can be aged.**
2. Copy images into `images/`.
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
  preparation, then **Link image**. For an image that isn't linked yet, the
  form starts from what the file name suggests. After linking, the next
  unlinked image is selected.
- **Suggest links from file names…** finds fish IDs (and `left`/`right`,
  `whole`/`section`) in file names such as `F001_L_section.jpg` and lists
  suggested links; untick any that are wrong and press **Link**.
- Click a fish in the fish table to list its images.

Relinking an image that already has readings updates those readings too.
Images with readings can't be unlinked; relink them instead. Fish metadata
is never edited in the app: change `metadata.csv` and press **Reload**.

## Reading an otolith

1. On the Project tab, choose your name in **Reader** (or **Add reader**), then
   **Start annotating**.
2. Choose an image. To change which fish it belongs to, click **change** next
   to the fish details (this opens the Link tab).
3. **Scale bar** (`s`): click both ends of the scale bar and enter its length
   in mm.
4. **Core** (`c`): click the core.
5. **Transect** (`t`): click along the reading axis from the core out to the
   edge. Add bends for a curved axis. The last point is the otolith edge.
   End the transect with **Enter**, **Esc**, **Finish transect**, or by
   double-clicking the edge point; the tool then switches to Annulus.
   **New transect** (`n`) starts another one; the primary transect (★) gives
   the age.
6. **Annulus** (`a`) / **Check** (`k`): click on or near the transect. Marks
   snap to the transect. You can also click the intensity profile below the
   image.
7. Record edge type, readability and comments. Everything saves
   automatically.

When you are done, click **Quit** (top right). This saves anything pending
and stops the app; closing the browser tab alone leaves R running it.

Scroll to zoom, drag to pan, `f` to fit. Right-click (or shift-click) removes
the nearest mark, transect point or scale point; `z` undoes.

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

## Development

```r
devtools::load_all()
devtools::test()
run_app(example_project())
```
