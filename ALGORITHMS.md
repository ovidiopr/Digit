# Choosing a digitizing method

Digit has four automatic methods and a manual one, all in **Digitization > Digitize**. If you are not sure, start with **Line following** for lines. For symbols, use **Color tracing** and then [**Convert to symbols**](#scatter-plots).

| Method | Best for | Avoid it when |
|---|---|---|
| **Line following** (F2) | Lines with a single Y value for each X | The line goes back on itself |
| **Line tracing** | Continuous lines, also steep ones | Another line of the same color touches it |
| **Symbol tracing** | Dotted or dashed lines, and symbols that share their color with something else | Symbols are farther apart than **Interval** allows |
| **Color tracing** (F3) | Scatter plots, and curves whose color appears nowhere else in the box | Text or other curves have the same color |
| **Digitize markers** (F4) | Poor images and overlapping curves | There are many points |

## What all methods have in common

* They look only for pixels similar to the **Color** of the curve, and only inside the [box](docs/box-and-grid.md#the-box).
* They ignore the grid lines that you have [removed](docs/box-and-grid.md#removing-grid-lines).
* Without markers, **Line following**, **Line tracing** and **Symbol tracing** start at the first matching pixel on the left, or on the right if you change **Scan direction**. If that pixel belongs to something else, add a marker on the curve or use **Digitize from here** in the right-click menu.

## Options in the Curve tab

| Option | Meaning |
|---|---|
| **Tolerance** | How different a color can be and still belong to the curve. Raise it for blurred images. Lower it when other elements are picked up. |
| **Scan direction** | Where to start and which way to go. In polar plots, left to right means counterclockwise (CCW). |
| **Step** | **Line following**: distance between points, in pixels. |
| **Interval** | **Line following**: how far above and below to look for the line. **Line tracing** and **Symbol tracing**: the largest gap to jump, in pixels. |
| **Line spread** | **Line tracing**, **Symbol tracing** and **Color tracing**: about the thickness of the line or the size of the symbols. Pixels within this distance become one point. |

## Scatter plots

The most reliable way to digitize symbols takes two steps:

1. Choose **Color tracing** (F3). It finds all the pixels of the symbols, so it gives many points for each one.
2. Choose **Digitization > Convert to symbols** (F10). Digit replaces the points of each symbol with a single point at its center.

Symbols that touch each other count as one. If something else in the box has the same color, such as a legend, leave it out with the [box](docs/box-and-grid.md#the-box), or use **Symbol tracing** in the first step.

## Line following

Digit moves along the X axis (the angle in polar plots), and at each step it takes the middle of the matching pixels near the last point.

* If it jumps to another curve, reduce **Interval**.
* If it loses the line on steep sections, increase **Interval** or use **Line tracing**.
* With three or more markers, it follows the path that they suggest. This is the best way through crossings.

## Line tracing

Digit starts at one point and spreads through all the connected pixels of the same color, jumping over gaps shorter than **Interval**. It then reduces the thick line to a thin one with **Line spread**.

* If it stops at a gap, increase **Interval** or add a marker on the other side.
* If it spreads into another element, reduce **Tolerance** or **Interval**, or shrink the box.

## Symbol tracing

Digit starts at one symbol and jumps to the next ones. Use **Convert to symbols** (F10) afterwards to get one point at the center of each symbol.

* Set **Interval** larger than the gap between neighboring symbols. If some are not reached, increase it or add markers on them.
* Set **Line spread** to about the size of a symbol. If neighboring symbols merge, reduce it.

## Color tracing

Digit takes every matching pixel in the box, connected or not, and groups those that are close together. It does not need a starting point, so gaps do not matter, but anything else of the same color is included. Shrink the box to leave out legends and labels.

## Digitize markers

The markers themselves become the data. Choose **Mode > Add markers**, click on every point, and then choose **Digitize markers**. Zoom in for better accuracy.

## After digitizing

* If the points are not centered on the line, use **Adjust curve** (F5), or **Adjust noisy curve** (F6) when the curve has sharp peaks.
* In scatter plots, use **Convert to symbols** (F10) to get one point at the center of each symbol.
* To correct small errors, see [Correct the curve](docs/plots.md#5-correct-the-curve).
