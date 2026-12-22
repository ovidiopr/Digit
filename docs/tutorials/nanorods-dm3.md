# Nanorods from a DM3 file

In this tutorial you measure the length, width and aspect ratio of the nanorods in a TEM image. The example is [05_particles.dm3](examples/05_particles.dm3), a DigitalMicrograph file. If your image is a JPG, PNG or TIFF file with a scale bar, follow [Nanorods from a JPG file](nanorods-jpg.md) instead.

## 1. Open the image

Choose **File > New map**, then **File > Load image**, and open `05_particles.dm3`. A map is the kind of document that Digit uses for images such as micrographs.

DM3 files store the pixel size, so there is no scale to set. The **Calibration** tab shows it: 1 px = 0.2063 nm.

![The DM3 image with its calibration](images/nanorods-dm3-1-loaded.png)

## 2. Analyze with the default settings

Open the **Particles** tab. If you cannot see it, press the small arrow at the right of the tabs. Scroll down and press **Analyze image**.

Rods that touch the edge of the image are left out, because **Exclude edge particles** is checked. Their real length is unknown.

![Result with the default settings](images/nanorods-2-defaults.png)

Most outlines are right, but three pale rods are cut in two (1, 2, 3). The one at the left edge (2) should not be counted at all. The summary (4) shows 50 particles, and the smallest is only 0.6 nm, which is noise.

## 3. Adjust the settings

Scroll back to the top of the **Particles** tab:

- Set **Smoothing (px)** to 3 (1). This removes the noise that makes the edges of the pale rods rough.
- Set **Split sensitivity (px)** to 6 (2). A larger value cuts fewer particles.

![The two settings to change](images/nanorods-3-settings.png)

> To change a value, type it. The mouse wheel also changes the value under the cursor, so scroll the panel with its scroll bar.

Press **Analyze image** again.

![Result with the new settings](images/nanorods-4-result.png)

Now there are 44 particles, one per rod, and all the rods are complete. Always look at the outlines before you trust the numbers.

If a particle is still wrong, choose **Map > Tool > Edit particles**. Click on a particle to select it, and use **Delete selected**, **Split selected** or **Merge selected**.

## 4. Export the measurements

Press **Export CSV...** in the **Particles** tab. The file has one row per rod. These are the columns that you need:

| Column | Meaning for a rod |
|---|---|
| `feret_max_nm` | Length |
| `feret_min_nm` | Width |
| `aspect` | Length divided by width |

The diameter in the summary is that of a circle with the same area as the rod. For the length and the width, use the CSV file.

For this image the averages and standard deviations are:

| | Mean | Standard deviation | Range |
|---|---|---|---|
| Length (nm) | 91.2 | 4.6 | 77.0 to 104.2 |
| Width (nm) | 28.0 | 1.3 | 24.2 to 31.6 |
| Aspect ratio | 3.26 | 0.18 | 2.73 to 4.16 |

Choose **File > Save** to keep the image and the outlines as a `.dig` project.

## How accurate is it?

The same 44 rods were measured with a separate program that uses another threshold and another definition of the width. It gave an average length of 91.4 nm, a width of 27.7 nm and an aspect ratio of 3.30. The differences between both methods are smaller than the differences between rods.

More about these tools: [Maps](../maps.md)
