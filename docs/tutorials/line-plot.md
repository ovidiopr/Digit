# Line plot

In this tutorial you extract two curves from a plot with linear axes. The example is [01_lines.png](examples/01_lines.png).

## 1. Load the image

Choose **File > Load image** (Ctrl+I) and open `01_lines.png`. Then choose **Edit > Original zoom**, so that the pixel positions in this tutorial match yours.

![The plot loaded in Digit](images/line-1-loaded.png)

## 2. Set the scale

Digit needs three points with known values: one at the top of the Y axis, the origin, and one at the right of the X axis.

Open the **Scale** tab (1). Three markers appear at the corners of the image: red (2), green (3) and black (4).

![The Scale tab and its three markers](images/line-2-scale-tab.png)

1. Drag the red marker to the top left corner of the axes, where X is 400 and Y is 1.
2. Drag the green marker to the bottom left corner, where X is 400 and Y is 0.
3. Drag the black marker to the bottom right corner, where X is 800 and Y is 0.
4. Type those values in the **Plot** boxes:

   | | X | Y |
   |---|---|---|
   | **Vector 1 (top)** | 400 | 1 |
   | **Origin** | 400 | 0 |
   | **Vector 2 (right)** | 800 | 0 |

5. Type the axis names in the two **Label** boxes. They become the column headers of the exported file.

The magnifier at the bottom left helps you to place each marker. You can also type its position in the **Image** boxes. In this example the positions are 99, 33 for the top, 99, 572 for the origin and 864, 572 for the right.

![The scale after placing the markers](images/line-3-scale-set.png)

> Every value depends on these three points, so place them with care.

## 3. Pick the curve color

Go back to the **Curve** tab. Choose **Mode > Curve color selection** (1) and click on the red curve (2). The **Color** box turns red.

![Picking the color of the red curve](images/line-4-color.png)

## 4. Digitize

Choose **Digitization > Digitize > Line following** (F2), or press the digitize button (1). A thin line is drawn over the curve and the values appear in the **Data** table (2).

![The red curve digitized](images/line-5-digitized.png)

## 5. Add the second curve

1. Press the green **+** at the right of the curve tabs (1), or choose **Curve > Add curve**.
2. Choose **Mode > Curve color selection** (2) and click on the blue curve.
3. Digitize it as before (3).

Both curves share the same scale.

![The blue curve digitized as a second curve](images/line-6-second-curve.png)

To name a curve, double-click its tab. Here they are called Sample A and Sample B.

## 6. Check and export

Open the **Plot** tab (1) at the bottom of the window and compare the result with the original image.

![The two digitized curves](images/line-7-plot.png)

Choose **File > Export** (2) to save the current curve as a CSV file. Select the tab of the other curve and export it too. Choose **File > Save** to keep the whole project as a `.dig` file.

## How accurate is it?

Compared with the [original data](examples/01_lines.csv), the largest error in the screenshots above is 0.006 on an axis that goes from 0 to 1. The average error is 0.001, which is less than one pixel of the image.

Next: [Scatter plot](scatter-plot.md)
