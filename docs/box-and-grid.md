# The box and the grid

The **Box** and **Grid** tabs of the side panel work in the same way in plots and maps.

## The box

The box is a shape with four corners that has two uses: it marks the area where Digit looks for the curve and the grid, and it defines how to straighten the image. In plots it always limits the digitization, so keep the whole curve inside it.

In polar plots, only the circle (or ellipse) that touches the four sides of the box counts as inside. Make the sides touch the outer circle of the plot.

Open the **Box** tab to see it, and then:

* Drag a **corner** to move it. Digit tries to keep the angles of the neighboring corners.
* Hold **Shift** while dragging a corner to move it freely.
* Hold **Alt** or **Ctrl** while dragging a corner to rotate the box.
* Drag the middle of a **side** to move that side.
* Type the coordinates of the corners for an exact position.

A red box has an invalid shape, with one corner pushed inwards. **Reset box** returns it to its initial position.

## Straightening the image

If the plot or map was photographed at an angle or scanned with a tilt:

1. Open the **Box** tab.
2. Hold **Shift** and drag each corner to a corner of the frame of the plot.
3. Click **Correct distortion**.

The area inside the box becomes an upright rectangle, and the rest of the image is removed.

> **Do this first.** Correcting the distortion cannot be undone, and it resets the document, including the scale, the curves and the measurements.

## Removing grid lines

Remove the grid only if it gets in the way, for example when it has a color similar to the curve or cuts it into pieces.

1. Open the **Grid** tab.
2. Pick the colors of the **Major grid**, the **Minor grid** and the **Background** with the button beside each one.
3. Click **Remove grid**.

Digit covers the lines with the background color, but the original image does not change. **Show/hide grid** switches the cover off and on.

If the result is not good, adjust these options and click **Remove grid** again:

| Option | Meaning |
|---|---|
| **Tolerance** | How different a color can be and still belong to the grid. |
| **Threshold** | How complete a line must be to count as grid. Lower it if lines are missed, and raise it if parts of the plot disappear. |
| **Mask size** | How much to widen the cover. Increase it if traces of the lines remain. |
| **Rebuild curve** | Fills the holes that the grid leaves in the curve. Choose the curve color first. Only in plots. |

**Merge mask** makes the change permanent in the image. Digitizing a plot does not need it. In a map, merge the mask if you want the particle and area tools to take it into account.
