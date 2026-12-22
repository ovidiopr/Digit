# Scatter plot

In this tutorial you extract the position of every symbol in a plot with two data series. The example is [02_scatter.png](examples/02_scatter.png). If you have not used Digit before, follow [Line plot](line-plot.md) first.

## 1. Load the image and set the scale

1. Choose **File > Load image**, open `02_scatter.png` and choose **Edit > Original zoom**.
2. In the **Scale** tab, place the three markers on the corners of the axes and type their values:

   | | X | Y |
   |---|---|---|
   | **Vector 1 (top)** | 0 | 12 |
   | **Origin** | 0 | 0 |
   | **Vector 2 (right)** | 10 | 0 |

## 2. Digitize the first series

In the **Curve** tab, choose **Mode > Curve color selection** (1) and click on an orange circle. Then choose **Digitization > Digitize > Color tracing** (F3) (2).

![The orange circles digitized with Color tracing](images/scatter-1-traced.png)

**Color tracing** finds all the pixels with the color of the circles. That gives 1602 points (3), but the plot has only 18 circles. The next step solves this.

> **Color tracing** also finds anything else that has the same color, such as the symbols in a legend. If your plot has a legend inside the axes, leave it out with the [plot box](../box-and-grid.md).

## 3. Convert the points to symbols

Choose **Digitization > Convert to symbols** (F10) (1). Digit finds each symbol that the digitized points touch, and replaces those points with one point at the center of the symbol.

![One point at the center of each circle](images/scatter-2-symbols.png)

Now the **Data** table (2) has 18 rows, one per circle. Compare the number in the **Resample** box with the number of symbols in the plot, to check that none is missing. Symbols that touch each other count as one.

## 4. Digitize the second series

1. Add a curve with **Curve > Add curve**.
2. Pick the color of a green square.
3. Choose **Color tracing** (F3) and then **Convert to symbols** (F10).

Open the **Plot** tab to see both series. Digit draws them as symbols, not as lines.

![Both series in the Plot tab](images/scatter-3-plot.png)

Export each series with **File > Export**.

## How accurate is it?

All 36 symbols are found. Compared with the [original data](examples/02_scatter.csv), the largest error is 0.007 h in time and 0.018 mM in concentration, which is less than one pixel.

Next: [Logarithmic plot with a grid](log-plot.md)
