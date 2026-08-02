import gleam/io
import gleam/option.{None}
import gleamy/bench
import pngleam
import simplifile

fn find_project_root(path: String) -> String {
  let toml = path <> "/gleam.toml"
  case simplifile.is_file(toml) {
    Ok(True) -> path
    _ -> find_project_root(path <> "/..")
  }
}

fn get_test_data_dir() -> String {
  let assert Ok(cwd) = simplifile.current_directory()
  find_project_root(cwd) <> "/test_data"
}

pub fn main() {
  let test_data_dir = get_test_data_dir()

  // Load sample PNGs from the test_data directory
  let assert Ok(png_small) =
    simplifile.read_bits(test_data_dir <> "/basn0g01.png")
  let assert Ok(png_medium) =
    simplifile.read_bits(test_data_dir <> "/basi2c16.png")
  let assert Ok(png_large) =
    simplifile.read_bits(test_data_dir <> "/basi6a16.png")
  let assert Ok(png_huge) =
    simplifile.read_bits(
      test_data_dir
      <> "/purepng.com-sitting-catcatcatsanimalspetscute-cat-25152016380020k8o.png",
    )

  io.println("Running decode benchmarks...")

  bench.run(
    [
      bench.Input("small (basn0g01)", png_small),
      bench.Input("medium (basi2c16)", png_medium),
      bench.Input("large (basi6a16)", png_large),
      bench.Input("huge (purepng.com-sitting-cat...)", png_huge),
    ],
    [
      bench.Function("parse_metadata", fn(data) {
        let assert Ok(_) = pngleam.parse_metadata(data)
        Nil
      }),
      bench.Function("parse_png", fn(data) {
        let assert Ok(_) = pngleam.parse_png(data)
        Nil
      }),
    ],
    [bench.Duration(1000), bench.Warmup(100)],
  )
  |> bench.table([bench.IPS, bench.Min, bench.P(99)])
  |> io.println()

  io.println("\nRunning encode benchmarks...")

  let assert Ok(parsed_small) = pngleam.parse_png(png_small)
  let assert Ok(parsed_medium) = pngleam.parse_png(png_medium)
  let assert Ok(parsed_large) = pngleam.parse_png(png_large)
  let assert Ok(parsed_huge) = pngleam.parse_png(png_huge)

  bench.run(
    [
      bench.Input("small (basn0g01)", parsed_small),
      bench.Input("medium (basi2c16)", parsed_medium),
      bench.Input("large (basi6a16)", parsed_large),
      bench.Input("huge (purepng.com-sitting-cat...)", parsed_huge),
    ],
    [
      bench.Function("render_png_rows", fn(png: pngleam.PngImage) {
        let assert Ok(_) =
          pngleam.render_png_rows(
            rows: png.image_data,
            width: png.metadata.width,
            height: png.metadata.height,
            colour_type: png.metadata.colour_type,
            bit_depth: png.metadata.bit_depth,
            palette: png.palette,
            compression_level: None,
          )
        Nil
      }),
    ],
    [bench.Duration(1000), bench.Warmup(100)],
  )
  |> bench.table([bench.IPS, bench.Min, bench.P(99)])
  |> io.println()
}
