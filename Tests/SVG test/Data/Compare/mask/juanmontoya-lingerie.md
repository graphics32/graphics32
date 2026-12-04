`juanmontoya-lingerie.svg` is often used as a svg test case because of the complex transformation, mask, and clipping it contains.

Unfortunately people tend to misinterpret the results.

The fact is that the original `juanmontoya-lingerie.svg` contains a mask clipping setup that causes it to render with most of the image clipped away in svg compliant renderers, but with everything visible in non-compliant renderers (and Inkscape).

| | What people expect | What they get in a browser | Actual svg |
| - | --- | ---| ---|
| **Result** | ![Expected](juanmontoya-lingerie%20fixed.png) |  ![Actual](juanmontoya-lingerie.png) |![Live](juanmontoya-lingerie.svg) |
| **Correct** | **No** - but pretty | **Yes** - unfortunately | |

The svg was produced by Inkscape, and the incorrect mask clipping setup is caused by [an age old known bug in Inkscape](https://gitlab.com/inkscape/inkscape/-/work_items/3183). Most likely first reported around 2006...

Graphics32 will work around the problem when the `SVG32_INKSCAPE` symbol is defined.

I have included a hand-edited "fixed" version of the image in `juanmontoya-lingerie fixed.svg` that produces the expected result.