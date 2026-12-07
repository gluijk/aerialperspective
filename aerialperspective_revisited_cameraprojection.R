# Aerial perspective emulating camera proyection
# www.overfitting.net
# https://www.overfitting.net/2025/12/perspectiva-aerea-desde-mapa-de.html


library(terra)
library(tiff)  # save 16-bit TIFF's
library(Rcpp)


cppFunction('
    NumericMatrix aerial_perspective_cpp(const NumericMatrix& DEM,
                                         double RESOLUTION,
                                         double fscale = 1.0) {
        int NROWS = DEM.nrow();
        int DIMX  = DEM.ncol();
    
        // maximum and final vertical size, scaled by fscale
        double maximo = Rcpp::max(DEM);
        int DIMY = (int) std::round(maximo / RESOLUTION * fscale);
        if (DIMY <= 0) DIMY = 0;
    
        // Precompute integer height matrix H, size NROWS x DIMX
        IntegerMatrix H(NROWS, DIMX);
        for (int j = 0; j < NROWS; ++j) {
            for (int i = 0; i < DIMX; ++i) {
                double v = DEM(j, i) / RESOLUTION * fscale;
                int h = (int) std::round(v);
                if (h < 0) h = 0;
                if (h > DIMY) h = DIMY;
                H(j, i) = h;
            }
        }
    
        // Output directly in the final orientation (equivalent to img[DIMY:1, ])
        NumericMatrix out(DIMY, DIMX); // initialized to 0
    
        // Process each column independently (no parallelism)
        for (int i = 0; i < DIMX; ++i) {
            int assigned = 0; // how many heights (from y=0) have already been assigned
    
            // traverse rows from last to first
            for (int jj = NROWS - 1; jj >= 0 && assigned < DIMY; --jj) {
                int h = H(jj, i);
                if (h <= assigned) continue; // contributes no new height
    
                double fill_value = double(jj + 1) / double(NROWS);
    
                // assign only the new segment: [assigned, h)
                for (int y = assigned; y < h; ++y) {
                    int row = DIMY - 1 - y;  // vertical inversion
                    out(row, i) = fill_value;
                }
    
                assigned = h;
            }
            // the remaining part stays 0 automatically
        }
    
        return out;
    }
')


# Versión con parámetros de corrección de las elevaciones
# para asemejarnos a una proyección de cámara
cppFunction('
    NumericMatrix aerial_perspective_cpp_camera(const NumericMatrix& DEM,
                                         double RESOLUTION,
                                         double fscale = 1.0,
                                         int row_centre = 1,
                                         double slope_factor = 1.0) {
        int NROWS = DEM.nrow();
        int DIMX  = DEM.ncol();

        if (slope_factor < 1.0) {
            Rcpp::stop("slope_factor debe ser >= 1.");
        }
        if (row_centre < 1 || row_centre > NROWS) {
            Rcpp::stop("row_centre debe estar entre 1 y nrow(DEM).");
        }

        // Minimo y maximo del DEM original (preservan DIMY y acotan el truncamiento)
        double min_orig = Rcpp::min(DEM);
        double max_orig = Rcpp::max(DEM);

        // maximum and final vertical size, scaled by fscale
        int DIMY = (int) std::round(max_orig / RESOLUTION * fscale);
        if (DIMY <= 0) DIMY = 0;

        // Indice base 0 de la fila central
        double c = static_cast<double>(row_centre - 1);
        double factor_diff = slope_factor - 1.0;

        // Precompute integer height matrix H, size NROWS x DIMX, usando DEM preprocesado
        IntegerMatrix H(NROWS, DIMX);
        for (int j = 0; j < NROWS; ++j) {
            double delta_fila = static_cast<double>(j) - c;
            double ajuste = delta_fila * factor_diff;

            for (int i = 0; i < DIMX; ++i) {
                double dem_adj = DEM(j, i) + ajuste;
                if (dem_adj < min_orig) dem_adj = min_orig;
                if (dem_adj > max_orig) dem_adj = max_orig;

                double v = dem_adj / RESOLUTION * fscale;
                int h = (int) std::round(v);
                if (h < 0) h = 0;
                if (h > DIMY) h = DIMY;
                H(j, i) = h;
            }
        }

        // Output directly in the final orientation (equivalent to img[DIMY:1, ])
        NumericMatrix out(DIMY, DIMX); // initialized to 0

        // Process each column independently (no parallelism)
        for (int i = 0; i < DIMX; ++i) {
            int assigned = 0; // how many heights (from y=0) have already been assigned

            // traverse rows from last to first
            for (int jj = NROWS - 1; jj >= 0 && assigned < DIMY; --jj) {
                int h = H(jj, i);
                if (h <= assigned) continue; // contributes no new height

                double fill_value = double(jj + 1) / double(NROWS);

                // assign only the new segment: [assigned, h)
                for (int y = assigned; y < h; ++y) {
                    int row = DIMY - 1 - y;  // vertical inversion
                    out(row, i) = fill_value;
                }

                assigned = h;
            }
            // the remaining part stays 0 automatically
        }

        return out;
    }
')


#################################################

# 3. PICU URRIELLU (NARANJO DE BULNES)


naranjo=mosaic(rast("MDT02-ETRS89-HU30-0056-3-COB2.tif"),
               rast("MDT02-ETRS89-HU30-0055-4-COB2.tif"), fun='mean')
naranjo
plot(naranjo)
RESOLUTION=res(naranjo)[1]  # 2m


# CROP
cropdef=ext(351000, 354000, 4780651, 4788300)
naranjocrop=crop(x=naranjo, y=cropdef)
naranjocrop
plot(naranjocrop)

MAXIMO=as.integer(global(naranjocrop, "max", na.rm=TRUE))  # 2613m


# Convert to matrix and save as TIFF
DEM=as.matrix(naranjocrop, wide=TRUE)
DEM=DEM[nrow(DEM):1, ncol(DEM):1]  # rotation to get view from Bulnes
hist(DEM, breaks=800)

DEM=DEM-min(DEM)
MAXIMO=max(DEM)  # new relative max 1874.9m
writeTIFF(DEM/max(DEM), "picuurriellu.tif", bits.per.sample=16, compression='LZW')

# Map legend scale
print(paste0("1km over the map of width=", ncol(DEM), " pixels corresponds to ",
             round(1000/RESOLUTION), " pixels"))


# Standard aerial perspective
img <- aerial_perspective_cpp_camera(DEM, RESOLUTION)
writeTIFF(1-img/max(img), paste0("profilespicuurriellu.tif"), bits.per.sample=16)

# Camera corrected aerial perspective
img <- aerial_perspective_cpp_camera(DEM, RESOLUTION, slope_factor = 1.4, row_centre = 2056)
writeTIFF(1-img/max(img), paste0("profilespicuurriellu2.tif"), bits.per.sample=16)


# Animation (8 frames)
f=1
for (slope_factor in seq(1, 1.4, length.out = 8)) {
    filename <- sprintf("urriellu_%05d.tif", f)
    img <- aerial_perspective_cpp_camera(DEM, RESOLUTION, fscale=1,
                                      slope_factor = slope_factor, row_centre = 2056)
    writeTIFF(1-img/max(img), filename, bits.per.sample=16)
    f=f+1
}