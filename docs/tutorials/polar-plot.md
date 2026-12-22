# Polar plot

In this tutorial you digitize a closed curve in polar coordinates and reduce the number of points. The example is [04_polar.png](examples/04_polar.png). If you have not used Digit before, follow [Line plot](line-plot.md) first.

## 1. Set a polar scale

1. Choose **File > Load image**, open `04_polar.png` and choose **Edit > Original zoom**.
2. In the **Scale** tab, set **Coordinates** to **Polar** (1). The boxes now ask for an angle θ, in degrees, and a radius ρ.
3. Drag the green marker to the center of the plot, the red one to the top of the outer circle and the black one to its right.
4. Type their values (2):

   | | θ | ρ |
   |---|---|---|
   | **Vector 1 (top)** | 90 | 1 |
   | **Origin** | 0 | 0 |
   | **Vector 2 (right)** | 0 | 1 |

![Polar scale with the origin at the center](images/polar-1-scale.png)

## 2. Digitize

In the **Curve** tab, choose **Mode > Curve color selection** (1), click on the purple curve and choose **Digitization > Digitize > Line following** (2). Digit goes around the center and returns the whole curve.

The gray grid does not disturb the result, because its color is different from the color of the curve.

![The polar curve digitized](images/polar-2-digitized.png)

## 3. Reduce the number of points

The curve has 1086 points, many more than it needs. To get one point about every 5 degrees:

1. Set **Points** to 73 in the **Resample** box (1).
2. Choose **Digitization > Resample > B-Splines** (2).

![The curve resampled to 73 points](images/polar-3-resampled.png)

**Edit > Undo** brings the original points back.

## 4. Check and export

The **Plot** tab shows the radius as a function of the angle. Export the values with **File > Export**. The first column is the angle.

![Radius as a function of the angle](images/polar-4-plot.png)

## How accurate is it?

Compared with the [original data](examples/04_polar.csv), the largest error of the 73 points is 0.005 on a radius that goes from 0 to 1.

More about plots: [Plots](../plots.md). Next tutorial: [Nanorods from a DM3 file](nanorods-dm3.md)
