# Logarithmic plot with a grid

In this tutorial both axes are logarithmic, and the grid has the same color as the curve. The example is [03_loglog_grid.png](examples/03_loglog_grid.png). If you have not used Digit before, follow [Line plot](line-plot.md) first.

## 1. Set a logarithmic scale

1. Choose **File > Load image**, open `03_loglog_grid.png` and choose **Edit > Original zoom**.
2. In the **Scale** tab, set **Scale** to **Logarithmic (10)** for both axes (1).
3. Place the three markers on the corners of the axes and type their values (2). Type the values themselves, not their exponents:

   | | X | Y |
   |---|---|---|
   | **Vector 1 (top)** | 1 | 100 |
   | **Origin** | 1 | 0.001 |
   | **Vector 2 (right)** | 100000 | 0.001 |

![Logarithmic scale on both axes](images/log-1-scale.png)

## 2. Set the plot box

The frame, the numbers and the curve are all black. The plot box tells Digit to look only inside the axes.

Open the **Box** tab (1) and drag the corners just inside the frame, or type their positions (2). Leave the tick marks of the Y axis outside the box.

![The plot box inside the axes](images/log-2-box.png)

## 3. See what the grid does

In the **Curve** tab, pick the color of the curve and choose **Digitization > Digitize > Line following**. Then choose **Edit > Fit best zoom**.

The thin line does not stay on the curve. Digit averages the black pixels above and below the curve, and some of them belong to the grid.

![The grid pulls the digitized line away from the curve](images/log-3-grid-problem.png)

## 4. Remove the grid

Open the **Grid** tab. **Major grid** is already black, which is the color of this grid. For another color, press the button beside it and click on a grid line.

Press **Remove grid** (the framed button). The grid disappears, but your image file does not change.

![The plot after removing the grid](images/log-4-grid-removed.png)

## 5. Digitize again and clean up

Go back to the **Curve** tab and digitize again. The line now follows the curve, except for the first point, which was found on a grid line at the edge of the box.

Choose **Mode > Delete points** (1) and drag a rectangle around the wrong point (2).

![Deleting the wrong first point](images/log-5-delete-point.png)

Choose **Mode > Cursor** when you finish, and check the result in the **Plot** tab.

![The digitized curve on logarithmic axes](images/log-6-plot.png)

Export the curve with **File > Export**.

## How accurate is it?

Compared with the [original data](examples/03_loglog_grid.csv), the typical error is 1.6% and the largest is 4.2%. On a logarithmic axis an error of one pixel is always the same percentage. Here one pixel is 2.2% of the gain, so use the largest image that you can get.

Next: [Polar plot](polar-plot.md)
