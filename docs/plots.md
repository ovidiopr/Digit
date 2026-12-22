# Digitizing plots

To digitize a curve, Digit needs to know two things: the scale of the axes and the color of the curve. Everything else has default values that you can adjust when the result is not good enough.

## The window

* The **side panel** on the left has four tabs: **Curve**, **Scale**, **Box** and **Grid**. The editing and digitizing tools work only while the **Curve** tab is selected.
* The **plot tabs** above the side panel are for images that contain several plots. Each plot has its own scale, box and curves.
* The **curve tabs** above the image hold the curves of the current plot. Double-click a tab to rename it, or drag it to change the order.
* The tabs below the image switch between the **Picture**, a **Plot** of the digitized data, and a **Log**.
* The panel on the right has the resampling and smoothing options, and the table with the data.

The status bar shows the position of the mouse in pixels and in plot coordinates.

## 1. Load the image

Choose **File > Load image**, or copy an image and choose **Edit > Paste image**. If the plot is tilted or distorted, [straighten it](box-and-grid.md#straightening-the-image) before anything else, because doing so resets the document.

## 2. Set the scale

Open the **Scale** tab. Three markers appear on the image: **Vector 1 (top)**, **Origin** and **Vector 2 (right)**.

1. Choose **Cartesian** or **Polar** in **Coordinates**.
2. Choose the scale of each axis: **Linear**, **Logarithmic (10)**, **Logarithmic (e)** or **Inverse**.
3. Drag each marker to a point whose coordinates you know, and type those coordinates under **Plot**.
4. Type a **Label** for each axis. The labels become the column names when you export the data.

The markers do not need to be at the origin or at the ends of the axes. Any three points work as long as they are not on one line. Tick marks that are far apart give the best accuracy.

In polar plots, the first coordinate is the angle θ in degrees and the second is the radius ρ.

## 3. Choose the curve color

Return to the **Curve** tab, choose **Mode > Curve color selection** and click on the curve. Zoom in first if the line is thin, so that you pick its center and not its blurred edge.

## 4. Digitize

Choose a method in **Digitization > Digitize**:

| The plot has | Try |
|---|---|
| A continuous line | **Line following** (F2) |
| A line that is steep, or has loops or gaps | **Line tracing** |
| Separate symbols | **Color tracing** (F3), and then [**Convert to symbols**](../ALGORITHMS.md#scatter-plots) (F10) |
| A curve whose color appears nowhere else | **Color tracing** (F3) |
| A curve that no automatic method can follow | Markers and **Digitize markers** (F4) |

[Choosing a digitizing method](../ALGORITHMS.md) explains each method and its options.

If Digit starts in the wrong place, for example in the legend, right-click on the curve in **Cursor** mode and choose **Digitize from here**. You can also shrink the [box](box-and-grid.md#the-box) to leave out the legend.

### Using markers

Choose **Mode > Add markers**. Click to add a marker, drag it to move it, and right-click to remove it. Markers have two uses:

* **As a guide.** Place some along the curve before you digitize, to help Digit through crossings and confusing areas. With three or more markers, a dashed line shows the path that they suggest.
* **As data.** Place one at every point you want, and choose **Digitization > Digitize > Digitize markers**.

## 5. Correct the curve

The tools in the **Mode** menu work directly on the image. Click the active tool again to return to **Cursor**.

* **Drag curve points** moves a point together with its neighbors. The number box beside the tool sets how far the effect reaches. Hold Shift to move only that point, and Alt to move only along Y (ρ in polar plots).
* **Correct segment** replaces everything between two points with a straight line. Drag from one point to the other. The rest of the curve does not change.
* **Correct steps** removes a jump. Drag from the last good point to where the curve should continue. The points in between become a straight line, and the rest of the curve beyond them, in the direction of the drag, moves up or down to meet it.
* **Group points** replaces the points inside a rectangle with their average.
* **Delete points** removes the points inside a rectangle.

The **Digitization** menu and the toolbar above the image act on the whole curve:

* **Adjust curve** (F5) moves each point to the center of the line.
* **Adjust noisy curve** (F6, in the toolbar) does the same but keeps the peaks and valleys of noisy curves.
* **Convert to symbols** (F10) replaces the points of each symbol with one point at its center. Use it after digitizing a scatter plot.
* **Up**, **Down**, **Left** and **Right** move the curve by one pixel.
* **Delete** clears the curve.

**Edit > Undo** reverts most changes to a curve, and brings back the previous curve if you digitize again.

## 6. Smooth and resample

**Smooth** (F9) reduces the noise. A larger **Kernel** smooths more, and a higher **Degree** follows sharp features better.

**Resample** replaces the points with evenly spaced ones. Set the number of **Points** and the **X** range on the right, and choose one of these in **Digitization > Resample**:

* **B-Splines** (F7) gives a smooth curve that passes near the points.
* **Splines** (F8) gives a smooth curve that passes through the points.
* **Linear** and **Polynomial** fit a single straight line or a single polynomial to the whole curve.

On logarithmic and inverse axes, **Interpolation behavior** in **Digitization > Plot options** decides whether the points are evenly spaced on the image (**Linear in plot**) or in value (**Linear in scale**).

## 7. Export the data

**File > Export** saves the current curve as a CSV file with two columns, X and Y, with five significant digits. Export each curve separately.

The file always uses a decimal point, whatever the settings of your system, and commas separate the columns.

**Edit > Copy curve** copies all the points of the current curve to the clipboard, ready to paste into a spreadsheet. It uses the decimal separator of your system.

**Plot > Export plot** saves the chart in the **Plot** tab as an image. **Plot > Set scale** changes the range shown in that chart, not the calibration of the image.

## Several curves or plots

* **Curve > Add curve**, or the **+** beside the curve tabs, adds a curve with its own color, options and markers.
* **Plot > Add plot**, or the **+** beside the plot tabs, adds a plot with its own scale and box.

## Plot options

**Digitization > Plot options** sets the default digitizing, resampling and dragging tools, the background color, and the visibility and color of the axes.
