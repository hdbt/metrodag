# Compute every layout. Many tests replace parts of the layout code, or compare
# two computations of one layout, and would pass on a stored layout without
# testing anything. test-layout-cache.R switches the cache on for its tests.
options(metrodag.layout_cache = FALSE)
