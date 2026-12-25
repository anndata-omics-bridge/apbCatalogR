"""Run with apb2's Python from the apbCatalogR checkout."""

from pathlib import Path
from subprocess import run
from tempfile import TemporaryDirectory

from apb2.api import read_parsed_levels, write_parsed_levels

with TemporaryDirectory() as tmp:
    run(
        [
            "Rscript",
            "-e",
            """
            devtools::load_all()
            dir <- commandArgs(TRUE)[1]
            utils::untar("inst/extdata/test-bundle/results.tar.gz", exdir = dir)
            path <- file.path(dir, "edge-prolfquapp.parquet")
            x <- read_parsed_levels(path)$levels[[1]]$X
            ion <- list(layers = list(fit = x + 1))
            p <- matrix(c(1, NA, 3, 4), 2, dimnames = list(rownames(x), c("P", "Q")))
            stats <- data.frame(p = c(0.05, NA), row.names = colnames(p))
            protein <- list(layers = list(agg = p), varm = list(fit = stats),
                            var = data.frame(protein_assignment = colnames(p)))
            append_parquet(path, list(peptidoform_ion = ion, protein = protein))
            """,
            tmp,
        ],
        check=True,
    )
    source = Path(tmp) / "edge-prolfquapp.parquet"
    target = Path(tmp) / "copy.parquet"
    write_parsed_levels(read_parsed_levels(source), target)
    for path in (source, target):
        result = read_parsed_levels(path)
        ion = result.levels["peptidoform_ion"]
        assert ion.layers["fit"].wide().equals(ion.layers[ion.primary_layer_name].wide() + 1)
        protein = result.levels["protein"]
        assert protein.obs.frame.equals(ion.obs.frame)
        assert protein.var.frame.rows() == [("P",), ("Q",)]
        assert protein.layers["agg"].wide().rows() == [(1, None), (3, 4)]
        assert protein.varm["fit"].rows() == [(0.05,), (None,)]
