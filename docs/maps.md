# Measuring maps and micrographs

Use a map to measure an image: a micrograph, a geographic map, a drawing or a color map.

![Digit with the particles of a micrograph](images/main-window-map.png)

## 1. Open the image

* **Ordinary images**: choose **File > New map**, and then **File > Load image** or **Edit > Paste image**.
* **DM3 files** (Gatan DigitalMicrograph): drop the file on the window, or load it into a new map. Digit uses the original intensities. If you move the `.dm3` file later, the saved project still opens, but works with the gray levels of the picture.

The tools are in the toolbar and in **Map > Tool**. The side panel has the tabs **Calibration**, **Features**, **Color bar**, **Particles**, **Areas**, **Box** and **Grid**. Use the arrows beside the tabs if they do not all fit.

If the image is tilted or distorted, [straighten it](box-and-grid.md#straightening-the-image) first.

## 2. Calibrate

Without a calibration, all results are in pixels. Check the current one in the **Calibration** tab.

* **DM3 files** are already calibrated if the file includes the pixel size.
* **Scale bar**: choose the tool, click both ends of the scale bar, and type its length and units. Zoom in to place the ends well.
* **Reference points**: choose the tool, click three points that are not on one line, and type their coordinates. This is the right choice for maps with coordinates or with different scales in X and Y.

Turn on **Y axis up (scale bar)** if you want Y to increase upwards. If you change the calibration later, the results are updated.

## Points, distances and shapes

| Tool | How to use it |
|---|---|
| **Point** | Click. |
| **Distance** | Click both ends. |
| **Angle** | Click three points. The second one is the corner. |
| **Polyline** | Click each point, and double-click to finish. Gives the length. |
| **Polygon (area)** | Click each corner, and double-click to finish. Gives the area and perimeter. |
| **Line profile** | Click each point, and double-click to finish. Shows the values along the line. |
| **Trace line** | Click the start of a line in the image and then its end, or double-click the start to follow the longest branch. Gives a polyline. |

You can also finish with Enter and cancel with Esc. Use **Select / edit** to select a shape and drag its points.

If **Trace line** fails, change its options in the **Features** tab: raise **Color tolerance** if the color varies, **Maximum line width (px)** for thick lines, and **Maximum gap (px)** for dashed ones.

The **Features** tab lists everything you have drawn and exports it as CSV:

* **Export vertices...** saves the coordinates of the points.
* **Export summary...** saves the measurements.
* **Export profile...** saves the selected line profile.

## Values from a color bar

1. Choose the **Colour bar** tool and click both ends of the color bar in the image.
2. Type the values at the ends and the units, and turn on the logarithmic scale if the bar needs it.

The status bar now shows the value under the mouse, and line profiles include it. **Export z grid...** in the **Color bar** tab saves the values of the whole image, taking one point every **Grid step (px)**. Colors that are not in the color bar have no value.

## Particles

Open the **Particles** tab, choose whether the particles are dark or bright, and click **Analyze image**. To analyze only a part, drag a rectangle with the **Particle region** tool.

**Analyze image** replaces all the particles, including your manual corrections, so adjust the options before you correct particles by hand.

### Options

| Option | Meaning |
|---|---|
| **Threshold method** | How to separate particles from the background. **Otsu** suits most images, **Triangle** suits images with few particles, and **Manual** uses your own value. |
| **Smoothing (px)** | Reduces noise before the detection. |
| **Opening radius (px)** | Removes small specks and thin bridges. |
| **Closing radius (px)** | Closes small gaps. |
| **Fill holes** | Includes the holes inside particles. |
| **Split touching particles** | Separates particles that touch each other. |
| **Split sensitivity (px)** | Despite its name, a higher value gives *fewer* splits. Raise it if single particles are cut in two. |
| **Diameter** and **Aspect ratio** | Leave out particles outside these limits. Zero means no limit. |
| **Exclude edge particles** | Leaves out particles cut by the edge of the image. |

Particles outside the diameter or aspect ratio limits stay in the image with a gray dashed outline, but do not count in the results.

### Correcting particles

Choose the **Edit particles** tool:

* **Select**: click a particle. Hold Shift to select more.
* **Add**: click on a particle that was not detected. **Click on the background detects by** sets whether it is found by **Threshold** or by **Color**.
* **Cut**: drag a line across a particle.

The buttons in the **Particles** tab delete, split, merge and smooth particles. Undo and redo also work here.

### Results

The tab shows the number of particles, the mean and standard deviation, median and range of the diameter, the mean and standard deviation of the aspect ratio, and two histograms.

* The **equivalent diameter** is that of a circle with the same area. For elongated particles it is neither the length nor the width.
* The **aspect ratio** is the longest dimension of the particle divided by the shortest.

**Export CSV...** saves one row for each particle. The names of the columns with a calibrated size also include the units:

| Column | Meaning |
|---|---|
| `id`, `x`, `y` | Number and position |
| `area_px`, `area` | Area in pixels and in calibrated units |
| `eq_diameter` | Equivalent diameter |
| `perimeter` | Perimeter |
| `feret_max`, `feret_min` | Longest and shortest dimensions: the length and width of a rod |
| `aspect` | Aspect ratio |
| `circularity` | 1 for a circle, lower for other shapes |
| `counted` | 1 if the particle counts in the results, 0 if it was left out |

## Areas of one color

Use the **Areas** tool for regions filled with one color, such as the countries of a map.

* Click inside a region to add it.
* Click an area to select it. Hold Shift to select more.
* Drag across an area to cut it.

In the **Areas** tab, raise the color tolerance if a region is only partly filled, and lower it if it spills into its neighbors. **Fill holes (names, symbols)** includes the text inside the region, and **Border growth (px)** includes its dark border.

The tab shows the number of areas, their total area and their perimeter, and exports them as CSV.

## Saving the results

Export from the buttons in each tab, because **File > Export** works only with plots. **File > Save** keeps the image, the calibration and all the measurements in a `.dig` project.
