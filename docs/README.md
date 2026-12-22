# Digit documentation

Digit works with two kinds of document, each in its own tab:

* A **plot** is an image of a graph from which you want the data of the curves.
* A **map** is an image that you want to measure, such as a micrograph or a geographic map.

## Guides

* [Digitizing plots](plots.md)
* [Choosing a digitizing method](../ALGORITHMS.md)
* [Measuring maps and micrographs](maps.md)
* [The box and the grid](box-and-grid.md)
* [Keyboard and mouse shortcuts](shortcuts.md)

## Tutorials

The [tutorials](tutorials/README.md) go through complete examples:

* [Line plot](tutorials/line-plot.md)
* [Scatter plot](tutorials/scatter-plot.md)
* [Logarithmic plot with a grid](tutorials/log-plot.md)
* [Polar plot](tutorials/polar-plot.md)
* [Nanorod sizes from a DM3 image](tutorials/nanorods-dm3.md)
* [Nanorod sizes from a JPG image](tutorials/nanorods-jpg.md)

## Working with files

* **New documents.** Digit starts with an empty plot. Choose **File > New plot** or **File > New map**, or click the **+** at the right end of the document tabs.
* **Opening images.** **File > Load image** puts an image in the current document. To measure an ordinary image, create a map first and then load the image into it.
* **Drag and drop.** When you drop files on the window, `.dig` projects open as they were saved, `.dm3` files open as maps, and other images open as plots. Files that you give on the command line open in the same way.
* **Saving.** **File > Save** writes a `.dig` project with the image, the calibration and all your work. An asterisk in the tab marks unsaved changes.
* **Old projects.** Use **File > Import old format…** in a plot to read digitizations saved in the old format.
* **Zoom.** Use the zoom box and buttons in the toolbar, or the commands in the **Edit** menu. Zooming in lets you place markers more precisely than one image pixel.

**Edit > Resize to zoom** is different from the zoom commands: it changes the size of the image itself, and it cannot be undone.
