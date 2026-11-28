# Image viewer components and 2D-map support

Status: design, branch `componentes`. Tabbed multi-document UI is out of scope
(see "Deferred" at the end).

## 1. Goals

1. Turn `TPlotImage` into an installable Lazarus component (palette page `Digit`).
2. Split it into a generic image viewer plus a plot-specific subclass.
3. Add `TMapImage` for 2D images (maps, TEM/SEM micrographs) with:
   calibrated measurement, colour-bar value extraction, feature digitizing and
   particle/grain statistics.
4. Keep the existing plot workflow and project files working unchanged.

## 2. Class hierarchy and units

```
TCustomControl
 └─ TImageViewer          uimageviewer.pas   image, zoom, whiteboard, markers, selection, XML image
     ├─ TPlotImage         uplotimage.pas     plots, curves, axes, plot box, grid mask, digitizer
     └─ TMapImage          umapimage.pas      calibration, features, colour bar, particles
```

Support units (no LCL controls, testable on their own):

| Unit | Content |
|---|---|
| `umapscale.pas` | `TMapScale`: image px <-> map coordinates (scale bar or 3 reference points) |
| `umapfeatures.pas` | `TMapFeature`, `TMapFeatureList`: points, polylines, polygons, measurements |
| `ucolorbar.pas` | `TColorBar`: colour -> value LUT, CIELab nearest match |
| `uparticles.pas` | threshold, Otsu, morphology, labelling, per-particle statistics |
| `digitimagereg.pas` | `Register` procedure (palette page `Digit`) |

## 3. Package

* `components/digitimage.lpk`, type RunAndDesignTime, required by `src/digit.lpi`
  (with `DefaultFilename` pointing at the package so `lazbuild` finds it without installing).
* Units used by the viewers move from `src/` to `components/` with `git mv` (history kept):
  `ucoordinates, uutils, ucurves, upolygons, uscale, umarker, ugrid, ucurvedigitizer, uplotimage`.
  They are removed from `digit.lpi`, otherwise FPC would find each unit twice.
* Requires: `LCL`, `BGRABitmapPack`; numlib units (`typ, ipf, spe, inv`) come from FPC.
* `.github/workflows/release.yml` gains `lazbuild --add-package-link components/digitimage.lpk`.
* The main form keeps creating the viewer at run time; no change to `umain.lfm` is needed
  for the component step.

## 4. Member allocation (from the current 142 methods)

### 4.1 Moves to `TImageViewer`

Fields: `FOldCursor, InMouseMove, MouseMovePos, FRunningAction, FCancelAction, FZoom,
FOptions, FImageName, FPlotImg, FZoomImg, FWhiteBoard, FMarkers, FMarkerUnderCursor,
FActiveMarker, FClickedMarker, FClickedPoint, FClickedCoord, FDragging, FSelectingRegion,
FSelectionRect, FImageIsLoaded, FIsChanged, FLastProcessMessages`.

Events: `OnChange, OnPrintMessage, OnShowProgress, OnHideProgress, OnRegionSelected,
OnMarkerDragged, OnZoomChanged`.

Methods: `GetPixel (3), SetZoom, ResetZoomImage, ZoomOriginal, ZoomIn, ZoomOut, ZoomFitBest,
ResizeToZoom, LoadImage (2), PasteImage, SetImageName, GetZoomImage, AddMarker(TMarker),
RepaintMarker, DeleteMarker (2), DeleteMarkerUnderCursor, DeleteActiveMarker, ClearMarkers,
ClearMarker, DrawMarker, MoveMarker (2), RedrawMarkers, SetMarkerUnderCursor, SetActiveMarker,
SetDragging, SetSelectingRegion, RepaintRegion, RepaintAll, CheckCancelStatus, SetCancelAction,
GetIsChanged, SetIsChanged, Paint, Resize, MouseDown/Move/Up (generic part), Reset (generic part),
SaveToXML/LoadFromXML (frame + image element)`.

Property names (`PlotImg`, `ZoomImg`, `WhiteBoard`, ...) stay as they are so `umain.pas`
compiles without changes; `Image` is added as an alias of `PlotImg`.

### 4.2 Stays in `TPlotImage`

`FState, FMarkerList, FAxesMarkers, FPlots, FPlotIndex, FDigitThread, FStartPi,
FCurrentDigitMode`, edition-mode fields, `OnStateChanged, OnActivePlot*, OnActiveCurve*`, and
every plot/curve/axes/digitize method (`Digitize*, AdjustCurve, Smooth, Interpolate,
CorrectCurve, Add/Delete/Move Plot and Curve, Undo/Redo, Axes properties, ConvertCoords`, ...).

### 4.2.1 Box and grid removal (shared)

The perspective box (`Box`, box/edge markers, drag actions, `UndistortImage`) and grid
removal (`GridMask`, `SwitchGrid`, `MergeGridMask`, `RemoveGrid`) live in `TImageViewer`, so
plots and maps both use them. The viewer owns one box; `TPlotImage` overrides the hooks
below to use the box of the active plot and the polar grid of its scale.

| Hook | Default | `TPlotImage` override |
|---|---|---|
| `GetBox` | own box | active plot box |
| `IsEditingBox` / `SetEditingBox` | `EditingBox` property | `State = piSetPlotBox` |
| `GridBoxes`, `GridIsPolar` | own box, cartesian | all plot boxes, scale coordinates |
| `RebuildGridCurves` | none | rebuilds the curves after removal |
| `ImageReplaced` (after undistort) | `ResetBox` | plot point markers, box state |

`TMapImage` leaves box editing when a map tool is picked and saves `<box>` and `<grid>`
under `<map>`. Undistorting a map resets it (features, calibration and raw data).

### 4.3 Virtual hooks in `TImageViewer`

| Hook | Default | `TPlotImage` override |
|---|---|---|
| `GetSourcePixel(X, Y)` | grid mask over image | inherited |
| `OverlayZoomImage` | copies the grid mask | inherited |
| `ImageSizeChanged` | resizes the grid mask, resets the box | inherited |
| `ScaleContent(Factor)` (in `ResizeToZoom`) | scales box and grid mask | plot boxes, curve points |
| `SyncMarkersToModel` / `SyncMarkersFromModel` | none | `UpdateMarkersInCurve/InImage` |
| `DrawContent(PaintRect)` (under markers) | none | state-dependent curve/axes/box |
| `DrawForeground(PaintRect)` (over markers) | none | hover dot |
| `MarkerRemoving(Marker, RealDelete)` | box marker bookkeeping | axes/curve marker bookkeeping |
| `RepaintForMarkerMove(Marker)` | repaint marker | full repaint with the virtual curve |
| `HandleMouseDown/Move/Up` | False | drag of curve points |
| `MarkerClicked`, `BeforeMarkerMove`, `AfterMarkerMove` | box drag actions | axes repaint |
| `MarkerDropped`, `MarkerDropDone` | box notifications, rotation | scale points |
| `MouseHover(X, Y)` | none | hover index |
| `CanStartRegion(Shift)`, `CanSelectRegion` | False, True | curve state and edition mode |
| `Reset` (virtual, called from `AfterConstruction`) | viewer fields | plots, state, drag fields |

XML reading and writing stays in `TPlotImage` for now; shared image-node helpers move
to `TImageViewer` when `TMapImage` needs them.

## 5. Project file

Root stays `<digitization version="2.0">`. The `<document>` node gets `Type="plot|map"`;
a missing attribute means `plot`, so all existing files load as before. `TMapImage`
writes a `<map>` node next to `<document>` (scale, colour bar, features, particle settings
and results). `TImageViewer.DocumentTypeOf(FileName)` reads only the attribute, so the main
form can create the right viewer before loading.

## 6. `TMapImage`

Coordinates are stored in image pixels (unzoomed), like curve points; markers live in
zoomed pixels and are rebuilt from the model, as in `TPlotImage`.

### 6.1 Calibration (`TMapScale`)

* Scale bar: two image points + length + unit; isotropic; origin at image top-left,
  Y down by default (option `YUp`).
* Reference points: three image points with map coordinates; affine with rotation and
  anisotropy, reusing `ChangeCoords` from `ucoordinates.pas`.
* From file: DigitalMicrograph files (`.dm3`) are read with LazScience `TSciDM3`
  (`uSciDM3`). `Axis[0]`, `Axis[1]` give per-axis origin, pixel size and units, so the
  map is calibrated on load: `x = (i - Ox) Sx`, `y = (j - Oy) Sy`. `SptUnits` gives the
  intensity units. The user can still recalibrate by hand.
* Uncalibrated images work in pixels.
* Lengths and areas are computed after transforming points to map coordinates,
  so anisotropic calibrations are handled correctly.

### 6.1.1 Raw intensity data

For DM3 files `TMapImage` keeps a `Single` raster with the raw values (counts, float),
besides the 8-bit display image. Line profiles, thresholds and histograms use the raw
values when present, and luminance otherwise. The project file stores the path of the
DM3 file and its calibration; the raw raster is re-read from that file when it exists,
otherwise the embedded PNG is used.

Dependencies: `digitimage.lpk` requires `LazScience`; `release.yml` clones
`github.com/ovidiopr/LazScience` and adds its package link.

### 6.2 Features and measurements (`TMapFeature`)

Kinds: point, polyline, polygon, distance, angle, profile. Each has name, colour,
points (image px) and is drawn on the whiteboard. Derived values: length, angle,
area (shoelace), perimeter, centroid. Undo/redo by snapshot of the feature list.
Export: CSV of features (one row per vertex) and of measurement summaries.

### 6.3 Line profile

Sampled along the polyline every image pixel with bilinear interpolation. Columns:
arc length (map units), x, y, luminance, R, G, B, and z when a colour bar is set.

### 6.4 Colour bar (`TColorBar`)

* User picks both ends of the bar and gives their values; linear or log scale.
* The bar is sampled (averaged across a small width) into a LUT of (CIELab, value).
* Pixel value = value of the nearest LUT entry; if dE exceeds the tolerance the result
  is NaN (text, axes, contour lines).
* Exact nearest-entry search with a last-colour memo (the planned 32x32x32 cache was
  dropped: its quantisation error was comparable to the colour steps of a bar).
* Outputs: z under cursor, z profile, z(x,y) grid over a region with chosen step (CSV).

### 6.5 Particles and grains (`uparticles.pas`)

1. The whole image (raw DM3 values or luminance) is copied once; a label image keeps the
   particle id of every pixel.
2. Optional Gaussian smoothing (sigma in px), then threshold: manual or Otsu of the
   analysed area; dark or bright objects.
3. Optional opening/closing (radius in px) and hole filling.
4. Touching particles are split by a watershed on the exact distance transform
   (Felzenszwalb-Huttenlocher). Pixels are flooded in decreasing distance with union-find;
   two basins stay apart only if both rise more than the split sensitivity h (px) above the
   level where they meet (h-maxima criterion), so rods are not cut. Without splitting this
   is plain 8-connected labelling.
5. Minimum area in calibrated units (and 4 px); optional exclusion of particles touching
   the analysed area's border.
6. Analyse image replaces all particles. A region replaces the particles inside it and
   adds new ones that do not overlap the rest, so several regions can be combined.
7. Edit particles tool: click selects (Shift/Ctrl adds), click on the background grows a
   particle from that point (the component under the click, split if it is a cluster),
   dragging across a particle cuts it along the line. Delete, Split (automatic, more
   sensitive h) and Merge (touching particles only) work on the selection. Edits are
   undoable together with the features.
8. Per particle: centroid, area, equivalent diameter, perimeter (Moore tracing of the
   outer contour, Vossepoel-Smeulders estimator 0.980 ne + 1.406 no - 0.091 nc),
   max/min Feret (convex hull of the pixel corners, in map coordinates), aspect ratio,
   circularity 4 pi A / P^2. Perimeter in map units uses sqrt(pixel area), exact for
   isotropic calibrations. Measurements follow calibration changes.
9. Summary (count, mean, sd, median), size histogram, outlines on the whiteboard,
   per-particle CSV. Projects save each outline as a start pixel and a chain code; the
   pixels and measurements are rebuilt when the project is opened.

Checked in Python mirrors of the Pascal code on ex03/ex04: the distance transform is exact
(SciPy), and outline tracing, chain code and scanline filling give back every pixel of 205
particles. ex04 gives 9 whole particles (sigma 3, h 6) instead of 58 objects; a 512 px region
of ex03 gives 196 (sigma 1, h 1.5) instead of 59.

## 7. Main form

* See section 9 for the tabbed documents.
* New actions: New plot (`FileNew`) and New map (`FileNewMap`), both create an empty tab. The Map menu, map tool actions and toolbar buttons are in `umain.lfm`.
* Plot actions are disabled (and plot-only toolbars hidden) in map mode.
* Status bar: calibrated x, y (and z with a colour bar).
* Small dialogs: calibration input, colour-bar values, particle settings, results
  (grid + histogram, TAChart).

## 8. Using the map mode

* File > New map creates an empty map; File > Load image then loads an image or DM3 file
  (replacing an image asks first). Opening or dropping a .dm3 file opens it as a map.
  DM3 files are calibrated from the file and keep their raw values.
* Pick a tool on the toolbar or in Map > Tool (they are actions, category `Map`), then click
  on the image. Clicking the active tool again releases it. The side panel tabs show the
  calibration, features, colour bar, particle settings, perspective box and grid removal.
* Box tab: drag the four corners (or type them) and correct the perspective; this resets
  the map. Grid tab: pick the grid and background colours on the image, then remove the grid.
  Distance and angle finish by themselves; polylines, polygons and profiles finish with a
  double click, Enter or Map > Finish drawing; Esc cancels.
* Scale bar, reference points and colour bar ask for their values after the last click.
* Select / edit: click a feature to select it, drag its square markers to move vertices
  (Shift+arrows move the clicked vertex by one pixel), Ctrl+Del deletes it. Undo/Redo in
  the Edit menu apply to features and particles.
* Selecting a line profile plots it under the feature list.
* Particle region: drag a rectangle to analyse it, or press Analyse image. Edit particles:
  see 6.5; Ctrl+Del deletes the selected particles.
* Status bar: pixel position, map coordinates, intensity (raw for DM3) and z.
* Projects are saved as .dig with `<document Type="map">`.

Checked outside Pascal (Python prototypes of the same algorithms): affine reference
calibration and its inverse, colour-bar lookup on a synthetic viridis map (mean error 0.13 %
of the range, contour pixels rejected), contour tracing on 555 random components, and
perimeter/Feret values on discs, an ellipse and a square.

## 9. Tabbed documents

The main form is a shell; every plot or map lives in its own tab.

* Tabs: `TExtPageCtrl` (ExtTabCtrls package) in `umain.lfm`, always visible. The add
  button pops up New plot / New map; each tab has a close button.
  The tab caption is the file name (`*` when modified), the hint is the full path.
* Units:
  * `udocframe.pas` – `TDocumentFrame` (TFrame): file name and saved state, `CanClose`
    (save prompt), zoom inset, message log, progress display, abstract `Viewer`,
    `SaveProject`, `UpdateControls`, `PasteImage`, `Undo`/`Redo`.
  * `uplotframe.pas` – `TPlotFrame`: the former plot panels of the main form (input
    panel, chart, data table, log) and their code, unchanged except for the shell
    references.
  * `umapframe.pas` – `TMapFrame`: `TMapImage` and the option tabs
    Calibration, Features, Colour bar, Particles, Box and Grid, with its own zoom inset and
    log. `AskValues` (small value dialog) lives here.
  * `uboxframe.pas` – `TBoxFrame`: box vertices and perspective correction.
  * `ugridframe.pas` – `TGridFrame`: grid colours, tolerances and removal; grid colours are
    picked with the next click on the image (`Pick`).
* Both documents put their options in a `TExtPageCtrl` (`pcInput`, button tabs), the same
  on every OS; the Box and Grid tabs hold a `TBoxFrame` and a `TGridFrame`. Box and grid
  shell actions go to `ActiveDocument.BoxFrame` / `GridFrame`.
* The shell keeps the single `ActionList`, main menu, toolbar, status bar and dialogs.
  Plot actions call the same-named method of the active `TPlotFrame`; zoom, undo/redo,
  paste, save and log actions use the active document of either kind. Frames refer to
  the shell through `DigitMainForm`.
* Only the active document updates the shared actions (`IsActive` guard), so hidden
  tabs cannot change them. Switching tabs is refused while a long action runs.
* New, Open (multi-select), drag and drop and command-line files open one tab each; a
  file that is already open is just shown, and the untouched empty tab is replaced.
  Closing a tab asks to save it; closing the window asks for every modified tab.
* Plot options are kept by the shell (`PlotOptions`), copied to new documents and saved
  on exit.
* Window size, position, state and panel widths are saved with LazScience `TSciRestorer`
  (in `umain.lfm`, same ini file, section and keys as the former `uRestore`; only the ini path
  is set in code). The
  restorer walks the whole form, so while one document is saved or restored the panels of
  the other tabs opt out with `Tag = -1`.
* Icons: one `TExtSVGImageList` (`ImageList`, 16 px base, extra scales up to 400 %) serves
  menus and action lists; toolbars use it with `ImagesWidth = 32`, the option tabs with
  `ImagesWidth.TabsWidth = 24`. The
  SVG sources are in `icons/`, see `icons/README.md`; map tools use indexes 68 to 78.
* Everything static is in the form files: the image viewers, the sub-frame `Viewer` links and
  the shell bindings. Code only sets run-time values (options, ini path, macOS shortcuts).
