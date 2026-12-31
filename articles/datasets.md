# Datasets

Use this guide to choose a generated or externally supplied dataset,
check what is required to obtain it, and continue with the appropriate
result shape. The functions below are representative; use the complete
[function
reference](https://jlmelville.github.io/snedata/reference/index.md) for
the full catalogue and argument details.

## Choose a dataset

| Choose this when you need… | Dataset family | Representative functions | Acquisition and scale |
|----|----|----|----|
| A simple manifold or curve with a controllable sample size | Basic synthetic data | [`sphere()`](https://jlmelville.github.io/snedata/reference/sphere.md), [`ball()`](https://jlmelville.github.io/snedata/reference/ball.md), [`helix()`](https://jlmelville.github.io/snedata/reference/helix.md), [`swiss_roll()`](https://jlmelville.github.io/snedata/reference/swiss_roll.md), [`s_curve()`](https://jlmelville.github.io/snedata/reference/s_curve.md), [`hairpin()`](https://jlmelville.github.io/snedata/reference/hairpin.md) | Generated locally; choose the number of rows. |
| Images with known angles and sizes | Rotating and resizing letter A | [`letter_a()`](https://jlmelville.github.io/snedata/reference/letter_a.md) | Generated locally. 888 grayscale images, or 771 with `hole = TRUE`, each 120 by 120 pixels. |
| Cluster and geometry stress tests from *How to Use t-SNE Effectively* | Distill t-SNE simulations | [`gaussian_data()`](https://jlmelville.github.io/snedata/reference/gaussian_data.md), [`two_clusters_data()`](https://jlmelville.github.io/snedata/reference/two_clusters_data.md), [`random_walk()`](https://jlmelville.github.io/snedata/reference/random_walk.md), [`trefoil_data()`](https://jlmelville.github.io/snedata/reference/trefoil_data.md) | Generated locally; choose the number of rows. |
| Paper-derived topology or hierarchy examples | PaCMAP and topological examples | [`s_curve_hole()`](https://jlmelville.github.io/snedata/reference/s_curve_hole.md), [`curve2d()`](https://jlmelville.github.io/snedata/reference/curve2d.md), [`synthetic_hierarchical_data()`](https://jlmelville.github.io/snedata/reference/synthetic_hierarchical_data.md), [`taspheres()`](https://jlmelville.github.io/snedata/reference/taspheres.md) | Generated locally; size is controlled by function arguments. |
| A fixed 3D point cloud for embedding experiments | Mammoth point clouds | [`download_mammoth10k()`](https://jlmelville.github.io/snedata/reference/download_mammoth10k.md), [`download_mammoth50k()`](https://jlmelville.github.io/snedata/reference/download_mammoth50k.md) | Downloaded JSON; 10,000 or 50,000 rows. |
| Grayscale image classification data with familiar train/test splits | MNIST and relatives | [`download_mnist()`](https://jlmelville.github.io/snedata/reference/download_mnist.md), [`download_fashion_mnist()`](https://jlmelville.github.io/snedata/reference/download_fashion_mnist.md), [`download_kuzushiji_mnist()`](https://jlmelville.github.io/snedata/reference/download_kuzushiji_mnist.md), [`download_qmnist()`](https://jlmelville.github.io/snedata/reference/download_qmnist.md) | Downloaded; 70,000 rows for MNIST, Fashion-MNIST, and Kuzushiji-MNIST, or 120,000 for QMNIST. |
| Small color images in ten classes | CIFAR-10 | [`download_cifar10()`](https://jlmelville.github.io/snedata/reference/download_cifar10.md), [`show_cifar()`](https://jlmelville.github.io/snedata/reference/show_cifar.md) | Downloaded; 60,000 images. The list result’s pixel matrix uses about 0.69 GiB. |
| Stereo views that vary object, pose, and lighting | Small NORB | [`download_norb_small()`](https://jlmelville.github.io/snedata/reference/download_norb_small.md), [`show_norb_object()`](https://jlmelville.github.io/snedata/reference/show_norb_object.md) | Downloaded; 48,600 image pairs. The complete list result’s pixel matrix uses about 3.34 GiB. |
| Multiple poses of individual objects | COIL object images | [`download_coil20()`](https://jlmelville.github.io/snedata/reference/download_coil20.md), [`download_coil100()`](https://jlmelville.github.io/snedata/reference/download_coil100.md), [`show_coil_object()`](https://jlmelville.github.io/snedata/reference/show_coil_object.md) | Downloaded; 1,440 or 7,200 images. Requires `png`; the COIL-100 list pixel matrix uses about 2.64 GiB. |
| Text documents for an embedding pipeline | 20 Newsgroups | [`download_twenty_newsgroups()`](https://jlmelville.github.io/snedata/reference/download_twenty_newsgroups.md) | Downloaded; 18,846 documents. Preprocess with tools such as `tm` or `tidytext`. |
| Genotypes with population labels and missing values | 1000 Genomes | [`download_1000_genomes()`](https://jlmelville.github.io/snedata/reference/download_1000_genomes.md) | About 747 MiB to download. 3,450 samples and 868 variants. |
| A small face-image collection | Frey and Olivetti faces | [`frey_faces()`](https://jlmelville.github.io/snedata/reference/frey_faces.md), [`olivetti_faces()`](https://jlmelville.github.io/snedata/reference/olivetti_faces.md) | Supplied by the suggested `RnavGraphImageData` package; 1,965 or 400 images. |
| The original data used in historical Isomap examples | Isomap datasets | [`download_isomap_swiss_roll()`](https://jlmelville.github.io/snedata/reference/download_isomap_swiss_roll.md), [`download_isomap_faces()`](https://jlmelville.github.io/snedata/reference/download_isomap_faces.md) | Downloaded MATLAB data; 20,000 Swiss-roll observations or 698 faces. Requires `R.matlab`. |

[`synthetic_hierarchical_data()`](https://jlmelville.github.io/snedata/reference/synthetic_hierarchical_data.md)
requires `colorspace` for its default full plotting colors. Use
`colors = "macro"` or `colors = "none"` to generate it without that
optional dependency.

MNIST contains handwritten digits. Fashion-MNIST substitutes clothing
images and Kuzushiji-MNIST substitutes cursive Japanese characters.
QMNIST reconstructs the digits from NIST and extends the test set to
60,000 images, giving 120,000 rows in total. Corresponding MNIST and
QMNIST images can differ at the pixel level, so their nearest neighbors
can also differ.

## Generate a local dataset

The sphere example needs no download or optional package. The seed makes
the sampled points reproducible.

``` r

library(snedata)

set.seed(2026)
sphere_data <- sphere(n = 200)

dim(sphere_data)
```

    ## [1] 200   4

``` r

round(range(sqrt(rowSums(sphere_data[c("x", "y", "z")]^2))), 6)
```

    ## [1] 1 1

The result has 200 rows, three coordinate columns, and a color column.
The coordinate norm is 1 for every row, confirming that the points lie
on the sphere’s surface.

## Evaluate an unrolling

How do you tell if you’ve done a good job of unrolling a Swiss roll?
With `as = "list"`, you get the coordinates of each point on the flat
sheet as well as on the roll. Let’s make the sheet a bit taller than
usual so it’s easier to see.

``` r

set.seed(42)
roll <- swiss_roll(n = 1500, max_z = 50, as = "list")
colors <- roll$meta$color

old <- par(mfrow = c(1, 2), mar = c(4, 4, 2, 1))
plot(
  roll$data[, c("x", "y")],
  col = colors,
  pch = 16,
  cex = 0.6,
  asp = 1,
  main = "Cross-section"
)
plot(
  roll$intrinsic,
  col = colors,
  pch = 16,
  cex = 0.6,
  asp = 1,
  xlab = "Arc length",
  ylab = "Height",
  main = "Unrolled sheet"
)
```

![The x-y cross-section spirals from red at the center to purple on the
outside. The same points form a rectangle when plotted by arc length and
height, with colors running from red on the left to purple on the
right.](datasets_files/figure-html/unroll-1.png)

``` r

par(old)
```

It might be tempting to use the angle `phi` as the horizontal
coordinate. But a quarter turn on the outside of the roll takes you a
lot further than a quarter turn on the inside. Using the distance along
the spiral (the arc length) gives the outer turns their fair share of
the sheet.

Give your embedding method the three columns of `roll$data` and plot the
result with the same colors. Can you follow the colors from one end to
the other without any jumps? Now pick a point and find its ten nearest
neighbors in `roll$intrinsic`. How many of them are still among its ten
nearest neighbors in your embedding?

The S-curve generators also return `noiseless` coordinates. For
[`s_curve_hole()`](https://jlmelville.github.io/snedata/reference/s_curve_hole.md)
the unrolling can place two points close together even when a path on
the surface has to go around the hole.

## Compare three hairpins

Fold a strip back on itself and you can bring its two ends quite close
together. If your embedding puts them next to each other, did it take a
shortcut across the gap? Or did it have trouble following the turn?

Let’s bend the same strip three ways. Resetting the seed keeps each of
the 4,000 points in the same place on the unrolled strip and adds the
same noise to its three coordinates after bending.

``` r

set.seed(42)
wide <- hairpin(as = "list")
set.seed(42)
tight <- hairpin(
  radius = 0.014,
  as = "list"
)
set.seed(42)
sharp <- hairpin(
  radius = 0.014,
  separation = 0.180,
  as = "list"
)
```

![Three x-z cross-sections on the same scale. The wide bend has a round
end. The tight bend brings the two faces close together. The wide, sharp
bend has two small rounded corners joined by a straight
line.](datasets_files/figure-html/hairpin-sections-1.png)

Follow the colors along each strip. The third hairpin has the gap of the
first and the bend radius of the second.

Embed `wide$data`, `tight$data` and `sharp$data` separately. You can use
`wide$intrinsic` as the reference for all three. Compare the tight bend
with the wide, sharp one. Does widening the gap from 0.028 to 0.180 get
rid of neighbors from the opposite face? Now compare the two wide bends.
Can you still follow the colors around both sharp corners without a
break?

The strip is always 1.3 units long. In the last example, a straight
section of length 0.152 separates the two quarter circles. The flat
faces are shorter than in the tight bend, and fewer points lie on the
curves than in the wide semicircle.

## Rotate and resize the letter A

Can you tell how far an A has turned and how big it is from its pixels?
What happens if you leave out all the nearly upright, medium-sized As?
Let’s try the idea from [Figure 4 of Budninskiy et
al. (2018)](https://arxiv.org/pdf/1806.09039#page=4) with a letter we
can draw ourselves.

``` r

a <- letter_a()
partial <- letter_a(hole = TRUE)
dim(a$data)
```

    ## [1]   888 14400

``` r

dim(partial$data)
```

    ## [1]   771 14400

![Two grids of capital As. From left to right the letters lean right,
stand upright and lean left. They increase in size from bottom to top.
The second grid has a rectangular gap in the
middle.](datasets_files/figure-html/letter-a-poses-1.png)

A sample of the input images at their known angles and sizes. The same
letters occupy the same positions in both panels.

With `hole = TRUE`, we leave out the 117 images with angles from -12 to
12 degrees and scales from 0.6 to 0.8, including the boundaries. The
remaining 771 keep their original IDs. For example,
`partial$meta$id[272]` is 285, so row 272 of `partial$data` has exactly
the same pixels as row 285 of `a$data`. To try a different hole, use
[`subset_images()`](https://jlmelville.github.io/snedata/reference/subset_images.md)
on `a`.

Give your embedding method just the pixels in `a$data`, then run it
again on `partial$data`. Color each map by `angle` and then by `scale`
from the matching `meta`. Can you still follow both changes around the
hole?

## Work with downloaded images

The MNIST-family, CIFAR-10, Small NORB, COIL and Isomap Faces
downloaders default to a wide data frame. Ask for `as = "list"` when you
want the shared image-result structure. Each row of `data` contains one
image, or a stereo image pair for Small NORB. Each row has a matching
row in `meta`. For training and testing sets, `meta$split` records which
set each image belongs to. The [canonical image-result
reference](https://jlmelville.github.io/snedata/reference/image-results.md)
documents the complete schema.

The following workflow requires network access and is not run while this
article is built.

``` r

mnist <- download_mnist(
  split = "training",
  as = "list"
)
dim(mnist$data)
show_mnist_digit(mnist, 1)
```

`mnist$data` has 60,000 rows and 784 pixel columns, and the final call
displays the first training digit. QMNIST, Fashion-MNIST, and
Kuzushiji-MNIST use the same visualization helper. For CIFAR-10, Small
NORB and COIL, see the matching helpers in the selection table.

For the Isomap face images, `download_isomap_faces(as = "list")` keeps
`pose1`, `pose2` and `lighting` in `meta`. Embed only `data`, then color
the embedding by one of these variables to see what it captures.

To reuse a download in another R session, save the whole result so the
labels and split information stay with the pixels.

``` r

saveRDS(mnist, "mnist.rds")
mnist <- readRDS("mnist.rds")
```

## Prepare 20 Newsgroups for an embedding

[`download_twenty_newsgroups()`](https://jlmelville.github.io/snedata/reference/download_twenty_newsgroups.md)
keeps the full message in `Text`. Headers can reveal the newsgroup,
signatures can group posts by author, and quoted replies can make two
messages look similar because they share a passage. If you want to
compare topics, try removing these parts before vectorizing the text.
Compare a few nearest neighbors with and without that step to see what
drives the similarity.

## Check for missing genotypes

The [1000 Genomes
example](https://jlmelville.github.io/snedata/reference/download_1000_genomes.md)
has 10,147 missing entries. That’s about 0.34% of the genotype matrix.
How much data would you keep if you dropped every row or column with a
missing value?

``` r

genomes <- download_1000_genomes(
  as = "list"
)
sum(complete.cases(genomes$data))
sum(colSums(is.na(genomes$data)) == 0)
```

Only 583 of the 3,450 samples have complete data across all 868
variants. If you keep all the samples, 197 variants have complete data.
The downloader leaves missing calls as `NA`. If you subset the samples,
use the same rows of `genomes$meta` for their population labels.

## Sources and terms for externally supplied data

The MIT license for `snedata` covers the package code, not data obtained
from external sources. Except where noted, the table below records the
statements available from the cited source pages when they were checked
on 2026-07-16. “No separate terms identified” means that the cited page
provides access or citation information but does not state a dataset
license; it should not be read as either permission or a restriction.
Users remain responsible for checking current upstream terms for their
intended use.

| Dataset family | Source and citation | Terms status |
|----|----|----|
| MNIST | The package uses the [`fgnt/mnist` mirror](https://github.com/fgnt/mnist) of Yann LeCun’s original files. Cite LeCun, Bottou, Bengio, and Haffner (1998), [*Gradient-Based Learning Applied to Document Recognition*](https://doi.org/10.1109/5.726791). | No separate dataset terms identified on the original page or mirror. |
| QMNIST | [Yadav and Bottou’s QMNIST repository](https://github.com/facebookresearch/qmnist) and their 2019 paper, *Cold Case: The Lost MNIST Digits*. | The upstream README states that QMNIST uses the repository’s [BSD-style license](https://github.com/facebookresearch/qmnist/blob/main/LICENSE). |
| Fashion-MNIST | The [Fashion-MNIST repository](https://github.com/zalandoresearch/fashion-mnist) and Xiao, Rasul, and Vollgraf (2017), *Fashion-MNIST: a Novel Image Dataset for Benchmarking Machine Learning Algorithms*. | The official repository publishes an MIT license. |
| Kuzushiji-MNIST | The [Kuzushiji-MNIST repository](https://github.com/rois-codh/kmnist) and Clanuwat et al. (2018), *Deep Learning for Classical Japanese Literature*. | The upstream README licenses the dataset and repository under [CC BY-SA 4.0](https://creativecommons.org/licenses/by-sa/4.0/) and supplies the requested attribution. |
| CIFAR-10 | The [CIFAR-10 source page](https://cave.cs.toronto.edu/kriz/cifar.html) and Krizhevsky (2009), *Learning Multiple Layers of Features from Tiny Images*. | The source page requests citation and supplies archive checksums; no separate dataset license is stated there. |
| Small NORB | The [NORB source and terms page](https://cs.nyu.edu/~yann/data/norb-v1.0/) and LeCun, Huang, and Bottou (2004), *Learning Methods for Generic Object Recognition with Invariance to Pose and Lighting*. | The source permits research use, prohibits sale, and requests citation. |
| COIL-20 and COIL-100 | Columbia’s [COIL-20](https://cave.cs.columbia.edu/repository/COIL-20) and [COIL-100](https://cave.cs.columbia.edu/repository/COIL-100) pages and the corresponding Nene, Nayar, and Murase (1996) technical reports. | The source pages provide download and citation information; no separate dataset license was identified on those pages. |
| 20 Newsgroups | Jason Rennie’s [20 Newsgroups page](http://qwone.com/~jason/20Newsgroups/) describes the by-date archive downloaded from the [Figshare mirror](https://ndownloader.figshare.com/files/5975967). The collection is associated with Lang (1995), *Newsweeder: Learning to Filter Netnews*. | No separate terms were identified on the by-date source page. The [UCI record for the related original collection](https://kdd.ics.uci.edu/databases/20newsgroups/20newsgroups.data.html) permits free educational use with attribution. |
| 1000 Genomes | [Affymetrix 6.0 genotypes and sample panel](https://ftp.1000genomes.ebi.ac.uk/vol1/ftp/release/20130502/supporting/hd_genotype_chip/) and [population descriptions](https://ftp.1000genomes.ebi.ac.uk/vol1/ftp/phase3/). The genotype file comes from the project’s AWS mirror. Cite the [1000 Genomes Project Consortium (2015)](https://doi.org/10.1038/nature15393) and [Diaz-Papkovich et al. (2019)](https://doi.org/10.1371/journal.pgen.1008432). | The [International Genome Sample Resource](https://www.internationalgenome.org/IGSR_disclaimer/) reports no project embargo and asks users to check reuse statements and cite the relevant publications (checked 2026-12-30). |
| Mammoth point clouds | The JSON files come from [Understanding UMAP](https://github.com/PAIR-code/understanding-umap), which describes their downsampling from the [Smithsonian woolly mammoth model](https://3d.si.edu/object/3d/mammuthus-primigenius-blumbach:341c96cd-f967-4540-8ed1-d3fc56d31f12). | The Smithsonian model is CC0; the Understanding UMAP repository is Apache-2.0 licensed. |
| Isomap Swiss roll and faces | Swiss roll is downloaded from an [archived MIT file](https://web.archive.org/web/20151031205619id_/http://web.mit.edu/cocosci/isomap/swiss_roll_data.mat); faces default to a commit-pinned mirror in [Mashimo/datascience](https://github.com/Mashimo/datascience). Cite Tenenbaum, de Silva, and Langford (2000), *A Global Geometric Framework for Nonlinear Dimensionality Reduction*. | No separate dataset terms were identified on the archived source pages. Terms for the faces mirror have not been assessed. |
| Frey and Olivetti faces | Supplied by the suggested [`RnavGraphImageData`](https://cran.r-project.org/package=RnavGraphImageData) package, whose documentation traces both datasets to Sam Roweis’s data page and credits Brendan Frey and AT&T Laboratories Cambridge respectively. | These are not downloaded or redistributed by `snedata`; no separate dataset terms were identified in the supplying package documentation. |
