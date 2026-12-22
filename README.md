# Digit

Digit recovers numbers from images. Give it a picture of a plot and it returns the data behind the curves; give it a map or a micrograph and it measures distances, angles, areas and particles.

![Digit with a digitized plot](docs/images/main-window-plot.png)

## What it does

**With plots**

* Digitizes line plots and scatter plots automatically, or point by point with markers.
* Works with Cartesian and polar coordinates, and with linear, logarithmic and inverse axes, even when the axes are not perpendicular.
* Handles several plots in one image and several curves in each plot.
* Removes grid lines that cross the curves and straightens tilted or distorted images.
* Corrects, smooths and resamples the digitized curves, and exports them as CSV.

**With maps and micrographs**

* Calibrates the image from a scale bar or from three known points. Gatan `.dm3` files bring their own calibration.
* Measures points, distances, angles, polylines, polygons and line profiles, and traces lines by their color.
* Turns colors into values with the color bar of the image.
* Detects particles and reports their size and aspect ratio, with histograms.
* Measures the area and perimeter of regions of one color.

Digit reads PNG, JPEG, TIFF, BMP, GIF and DM3 images, and you can also paste an image from the clipboard.

## Installation

Installers for Windows, macOS and Linux are on the [releases page](https://github.com/ovidiopr/Digit/releases).

* **Windows**: run the `.exe` installer.
* **macOS**: open the `.dmg` file and copy Digit to your Applications folder. If macOS refuses to open it the first time, allow it in **System Settings > Privacy & Security**.
* **Debian, Ubuntu, Raspberry Pi OS**: download the `.deb` file for your processor and install it with `sudo apt install ./` followed by the name of the file.

For other systems, Digit can be compiled with [Lazarus](https://www.lazarus-ide.org/).

Digit looks for new versions when it starts. You can turn this off with **Help > Check for updates at startup**, or check at any time with **Help > Check for updates…**.

## Your first plot in five steps

1. Choose **File > Load image**, or copy the image and choose **Edit > Paste image**.
2. In the **Scale** tab of the side panel, drag the three scale markers to points of the axes whose values you know, and type those values.
3. Go back to the **Curve** tab, choose **Mode > Curve color selection** and click on the curve.
4. Choose **Digitization > Digitize > Line following** (F2).
5. Choose **File > Export** to save the points as CSV, and **File > Save** to keep the project.

## Documentation

* [Tutorials](docs/tutorials/README.md): complete examples, step by step.
* [Digitizing plots](docs/plots.md)
* [Choosing a digitizing method](ALGORITHMS.md)
* [Measuring maps and micrographs](docs/maps.md)
* [The box and the grid](docs/box-and-grid.md): limiting the working area, straightening the image and removing grid lines.
* [Keyboard and mouse shortcuts](docs/shortcuts.md)

## License

Digit is free software, distributed under the [GNU General Public License, version 3](LICENSE). The sources of the icons are listed in [icons/README.md](icons/README.md).
