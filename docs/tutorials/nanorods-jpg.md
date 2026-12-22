# Nanorods from a JPG file

In this tutorial you measure the length, width and aspect ratio of the nanorods in a TEM image that has a scale bar. The example is [05_particles.jpg](examples/05_particles.jpg). If you have the original DM3 file, follow [Nanorods from a DM3 file](nanorods-dm3.md) instead, because it already contains the scale.

## 1. Open the image

Choose **File > New map**, then **File > Load image**, and open `05_particles.jpg`. A map is the kind of document that Digit uses for images such as micrographs.

The **Calibration** tab says **Not calibrated (pixels)**, because a JPG file has no scale.

## 2. Set the scale from the scale bar

1. Choose **Edit > Original zoom** (1) and scroll until you see the whole scale bar.
2. Choose **Map > Tool > Scale bar** (2).
3. Click on the left end of the bar (3) and then on the right end (4). The magnifier at the bottom left helps you to find the exact edge.

![Clicking on both ends of the scale bar](images/nanorods-jpg-1-bar.png)

4. Type the length and the units of the bar, 100 and nm, and press **OK**.

![Typing the length of the scale bar](images/nanorods-jpg-1b-length.png)

The bar is 490 pixels long, so the **Calibration** tab now shows 1 px = 0.2041 nm. Choose **Edit > Fit best zoom** to see the whole image again.

## 3. Analyze with the default settings

Open the **Particles** tab. If you cannot see it, press the small arrow at the right of the tabs. Scroll down and press **Analyze image**.

Rods that touch the edge of the image are left out, because **Exclude edge particles** is checked. Their real length is unknown.

![Result with the default settings](images/nanorods-jpg-2-defaults.png)

Most outlines are right, but one pale rod is cut in two (1). The summary (2) shows 47 particles, and the smallest is only 0.5 nm, which is noise.

## 4. Adjust the settings

Scroll back to the top of the **Particles** tab:

- Set **Smoothing (px)** to 3 (1). This removes the noise that makes the edges of the pale rods rough.
- Set **Split sensitivity (px)** to 6 (2). A larger value cuts fewer particles.

![The two settings to change](images/nanorods-3-settings.png)

> To change a value, type it. The mouse wheel also changes the value under the cursor, so scroll the panel with its scroll bar.

Press **Analyze image** again. Now there are 44 particles, one per rod.

![Result with the new settings](images/nanorods-jpg-3-analyzed.png)

## 5. Remove the rod under the scale bar

The scale bar is as dark as the rods. It touches the framed rod, and part of the bar is inside its outline. The safest solution is to leave that rod out:

1. Choose **Map > Tool > Edit particles** (1).
2. Click on the rod (2). Its outline turns yellow.
3. Press **Delete selected** (3) in the **Particles** tab.

![Deleting the rod that touches the scale bar](images/nanorods-jpg-4-edit.png)

This leaves 43 rods. The other rods that the bar and its label cover also touch the edge of the image, so they were already left out.

## 6. Export the measurements

Press **Export CSV...** in the **Particles** tab. The file has one row per rod. These are the columns that you need:

| Column | Meaning for a rod |
|---|---|
| `feret_max_nm` | Length |
| `feret_min_nm` | Width |
| `aspect` | Length divided by width |

The diameter in the summary is that of a circle with the same area as the rod. For the length and the width, use the CSV file.

For this image the averages and standard deviations are:

| | Mean | Standard deviation |
|---|---|---|
| Length (nm) | 90.2 | 4.6 |
| Width (nm) | 27.7 | 1.3 |
| Aspect ratio | 3.26 | 0.18 |

Choose **File > Save** to keep the image and the outlines as a `.dig` project.

## How accurate is it?

The DM3 file of the same image gives a length of 91.2 nm, a width of 28.0 nm and the same aspect ratio. The sizes from the JPG file are 1.1% smaller, because the scale bar gives 0.2041 nm per pixel and the DM3 file says 0.2063. Aspect ratios do not depend on the scale, but sizes are only as good as the scale bar.

More about these tools: [Maps](../maps.md)
