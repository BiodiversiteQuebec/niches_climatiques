# Uses utilisation_territoire_2020 and transforms water cells to a mask
# The GRHQ is very messy and large and the GADM does not get land around the FSL right
# 20, 21, 23, 24, 25, 26, 27 (20 à 27) are water

### Should put this when generating the predictors to associate the mask with a given predictor raster

library(terra)

### Turn non water UT and COTQ into a land mask

cmd <- r"[nohup gdal_calc.py --overwrite -A utilisation_territoire_2020.tif --outfile=land_ut.tif --calc='((A<20)|(A>27))&(A!=65535)&(A!=32767)&(A!=0)' --type=Byte --NoDataValue=0 --co COMPRESS=DEFLATE --co TILED=YES --co BIGTIFF=YES > nohup.out 2>&1 &]"
system2("bash", c("-c", shQuote(cmd)))

cmd <- r"[nohup gdal_calc.py --overwrite -A COTQ_2025_V2.tif --outfile=land_cotq.tif --calc='(A!=9)&(A!=0)' --type=Byte --NoDataValue=0 --co COMPRESS=DEFLATE --co TILED=YES --co BIGTIFF=YES > nohup.out 2>&1 &]"
system2("bash", c("-c", shQuote(cmd)))

### Adapt land mask resolution to predictors QC

cmd <- r"[T=predictors_200_QC.tif; read xmin ymin xmax ymax w h < <(gdalinfo -json "$T" | jq -r '[.cornerCoordinates.lowerLeft[], .cornerCoordinates.upperRight[], .size[]] | @tsv'); gdalwarp -t_srs "$(gdalsrsinfo -o wkt "$T")" -te $xmin $ymin $xmax $ymax -ts $w $h -r max -srcnodata None -dstnodata None -ot Byte -multi -wo NUM_THREADS=ALL_CPUS -wm 2048 -co COMPRESS=DEFLATE -co TILED=YES -co BIGTIFF=IF_SAFER land_ut.tif land_ut_mask_qc.tif && gdal_edit.py -a_nodata 0 land_ut_mask_qc.tif]"
system2("bash", c("-c", shQuote(cmd)))

cmd <- r"[T=predictors_200_QC.tif; read xmin ymin xmax ymax w h < <(gdalinfo -json "$T" | jq -r '[.cornerCoordinates.lowerLeft[], .cornerCoordinates.upperRight[], .size[]] | @tsv'); gdalwarp -t_srs "$(gdalsrsinfo -o wkt "$T")" -te $xmin $ymin $xmax $ymax -ts $w $h -r max -srcnodata None -dstnodata None -ot Byte -multi -wo NUM_THREADS=ALL_CPUS -wm 2048 -co COMPRESS=DEFLATE -co TILED=YES -co BIGTIFF=IF_SAFER land_cotq.tif land_cotq_mask_qc.tif && gdal_edit.py -a_nodata 0 land_cotq_mask_qc.tif]"
system2("bash", c("-c", shQuote(cmd)))

ut_mask <- rast("land_ut_mask_qc.tif")
cotq_mask <- rast("land_cotq_mask_qc.tif")
land_mask <- max(c(ut_mask, cotq_mask), na.rm = TRUE)

writeRaster(land_mask, "land_mask_qc.tif", overwrite = TRUE)

### Adapt land mask resolution to predictors NA

cmd <- r"[T=predictors_500_NA.tif; read xmin ymin xmax ymax w h < <(gdalinfo -json "$T" | jq -r '[.cornerCoordinates.lowerLeft[], .cornerCoordinates.upperRight[], .size[]] | @tsv'); gdalwarp -t_srs "$(gdalsrsinfo -o wkt "$T")" -te $xmin $ymin $xmax $ymax -ts $w $h -r max -srcnodata None -dstnodata None -ot Byte -multi -wo NUM_THREADS=ALL_CPUS -wm 2048 -co COMPRESS=DEFLATE -co TILED=YES -co BIGTIFF=IF_SAFER land_ut.tif land_ut_mask_na.tif && gdal_edit.py -a_nodata 0 land_ut_mask_na.tif]"
system2("bash", c("-c", shQuote(cmd)))

cmd <- r"[T=predictors_500_NA.tif; read xmin ymin xmax ymax w h < <(gdalinfo -json "$T" | jq -r '[.cornerCoordinates.lowerLeft[], .cornerCoordinates.upperRight[], .size[]] | @tsv'); gdalwarp -t_srs "$(gdalsrsinfo -o wkt "$T")" -te $xmin $ymin $xmax $ymax -ts $w $h -r max -srcnodata None -dstnodata None -ot Byte -multi -wo NUM_THREADS=ALL_CPUS -wm 2048 -co COMPRESS=DEFLATE -co TILED=YES -co BIGTIFF=IF_SAFER land_cotq.tif land_cotq_mask_na.tif && gdal_edit.py -a_nodata 0 land_cotq_mask_na.tif]"
system2("bash", c("-c", shQuote(cmd)))

ut_mask <- rast("land_ut_mask_na.tif")
cotq_mask <- rast("land_cotq_mask_na.tif")
land_mask <- max(c(ut_mask, cotq_mask), na.rm = TRUE)

#writeRaster(land_mask, "land_mask_na.tif", overwrite = TRUE)

QC <- st_read("../qc/QC.gpkg")
w <- rast("predictors_500_NA.tif")$water
w <- mask(w, QC, inverse = TRUE)
w <- ifel(w < 1, 1, NA)
#w <- mask(w, land_mask)
w <- sum(w, land_mask, na.rm = TRUE)

writeRaster(w, "land_mask_na.tif", overwrite = TRUE)

#png("plot.png", width = 6, height = 6, units = "in", res = 300); plot(w); dev.off()