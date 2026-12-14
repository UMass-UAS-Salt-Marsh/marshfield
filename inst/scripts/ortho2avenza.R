# quick and dirty: save UAS ortho for Avenza
# B. Compton, 22 Oct 2026


library(terra)
library(sf)


source <- 'U:/projects/uas_veg/sites/esx/orthos/esx_2026_08_21_mid_micap_ortho.tif'
result <- 'D:/share/web/uas/uas2026/uas_aug21.tif'

bands <- c(4, 2, 1)                     # MicaSense band order is B, G, Pan, R, RE, NIR, so RGB is 4, 2, 1
stretch <- c(0.02, 0.98)                # percentile stretch for converting 16-bit to 8-bit

# Get stretch limits from a sample (reads from overviews, so it's fast). Use the same limits
# for all bands so color balance is preserved
s <- spatSample(rast(source)[[bands]], 1e6, method = 'regular', na.rm = TRUE)
lim <- range(sapply(s, quantile, probs = stretch))
scale <- c('-scale', lim, 0, 255)

# Write an Avenza-friendly COG. Use gdal_translate directly rather than terra::writeRaster,
# because the COG driver is CreateCopy-only, so terra builds the whole raster in memory first.
# Nodata goes in an internal mask, as JPEG can't hold nodata values
gdal_utils('translate', source, result,
           options = c('-of', 'COG',
                       as.vector(rbind('-b', bands)), '-colorinterp', 'red,green,blue',
                       '-ot', 'Byte', scale, '-a_nodata', 'none', '-mask', '1',
                       '-co', 'COMPRESS=JPEG', '-co', 'QUALITY=85', '-co', 'BLOCKSIZE=512',
                       '-co', 'BIGTIFF=IF_SAFER', '-co', 'NUM_THREADS=ALL_CPUS'))
