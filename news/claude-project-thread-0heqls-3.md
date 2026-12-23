* Building a `plot.gg_udependent()` plot no longer touches the graphics device. A
  script that never draws the plot gets no stray `Rplots.pdf`, and printing to
  an open `pdf()` or `png()` device no longer starts with a blank page.
