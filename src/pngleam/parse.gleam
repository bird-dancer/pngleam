import gleam/bool
import gleam/int
import gleam/list
import gleam/option.{type Option, Some}
import gleam/result
import gzlib

pub type Error {
  InvalidSignature
  ChecksumMismatch
  MissingHeaderChunk
  MissingIENDChunk
  InvalidChunkData
  InvalidColourType
  InvalidParsedBitDepth
  InvalidCompressionType
  InvalidFilterMethod
  InvalidInterlaceMethod
  InvalidPalette
  InvalidRowFilterType
  InvalidRowData
  InvalidDeflateData
}

pub type RawChunkData {
  RawChunkData(tag: BitArray, data: BitArray, rest: BitArray)
}

pub fn chunk(data: BitArray) -> Result(RawChunkData, Error) {
  case data {
    <<
      data_size:32,
      tag:bytes-4,
      data:bytes-size(data_size),
      checksum:32,
      rest:bytes,
    >> ->
      case gzlib.crc32(tag) |> result.try(gzlib.crc32_continue(_, data)) {
        Ok(crc) if crc == checksum -> Ok(RawChunkData(tag:, data:, rest:))
        _ -> Error(ChecksumMismatch)
      }
    _ -> Error(InvalidChunkData)
  }
}

pub fn signature(data: BitArray) -> Result(BitArray, Error) {
  case data {
    <<137, 80, 78, 71, 13, 10, 26, 10, rest:bytes>> -> Ok(rest)
    _ -> Error(InvalidSignature)
  }
}

pub type ParsedHeader {
  ParsedHeader(
    width: Int,
    height: Int,
    colour_type_code: Int,
    bit_depth: Int,
    interlace_method: Int,
  )
}

pub fn header(header_data: BitArray) -> Result(ParsedHeader, Error) {
  case header_data {
    <<
      width:32,
      height:32,
      bit_depth,
      colour_type_code,
      compression_method,
      filter_method,
      interlace_method,
    >> -> {
      use _ <- result.try(case colour_type_code, bit_depth {
        0, 1 | 0, 2 | 0, 4 | 0, 8 | 0, 16 -> Ok(Nil)
        2, 8 | 2, 16 -> Ok(Nil)
        3, 1 | 3, 2 | 3, 4 | 3, 8 -> Ok(Nil)
        4, 8 | 4, 16 -> Ok(Nil)
        6, 8 | 6, 16 -> Ok(Nil)
        0, _ | 2, _ | 3, _ | 4, _ | 6, _ -> Error(InvalidParsedBitDepth)
        _, _ -> Error(InvalidColourType)
      })
      use <- bool.guard(
        compression_method != 0,
        return: Error(InvalidCompressionType),
      )
      use <- bool.guard(filter_method != 0, return: Error(InvalidFilterMethod))
      use <- bool.guard(
        interlace_method != 0 && interlace_method != 1,
        return: Error(InvalidInterlaceMethod),
      )

      Ok(ParsedHeader(
        width:,
        height:,
        colour_type_code:,
        bit_depth:,
        interlace_method:,
      ))
    }
    _ -> Error(InvalidChunkData)
  }
}

pub type PngDataState(rgb) {
  PngDataState(
    palette: Option(List(rgb)),
    image_data: List(BitArray),
    other_data: List(#(BitArray, BitArray)),
  )
}

pub fn do_parse_palette(
  data: BitArray,
  palette: List(rgb),
  make_rgb: fn(Int, Int, Int) -> rgb,
) -> Result(List(rgb), Nil) {
  case data {
    <<>> -> Ok(list.reverse(palette))
    <<r, g, b, data:bits>> ->
      do_parse_palette(data, [make_rgb(r, g, b), ..palette], make_rgb)
    _ -> Error(Nil)
  }
}

pub fn do_image_data(
  data: BitArray,
  state: PngDataState(rgb),
  make_rgb: fn(Int, Int, Int) -> rgb,
) -> Result(PngDataState(rgb), Error) {
  case data {
    <<>> -> Error(MissingIENDChunk)
    data ->
      case chunk(data) {
        Ok(RawChunkData(tag:, data:, rest:)) ->
          case tag {
            <<"PLTE">> ->
              case do_parse_palette(data, [], make_rgb) {
                Ok(palette) ->
                  do_image_data(
                    rest,
                    PngDataState(..state, palette: Some(palette)),
                    make_rgb,
                  )
                Error(Nil) -> Error(InvalidPalette)
              }
            <<"IDAT">> ->
              do_image_data(
                rest,
                PngDataState(..state, image_data: [data, ..state.image_data]),
                make_rgb,
              )
            <<"IEND">> if data == <<>> ->
              Ok(
                PngDataState(
                  ..state,
                  image_data: state.image_data |> list.reverse,
                  other_data: state.other_data |> list.reverse,
                ),
              )
            <<"IEND">> -> Error(InvalidChunkData)
            _ ->
              do_image_data(
                rest,
                PngDataState(..state, other_data: [
                  #(tag, data),
                  ..state.other_data
                ]),
                make_rgb,
              )
          }
        Error(e) -> Error(e)
      }
  }
}

@external(erlang, "binary", "at")
@external(javascript, "../pngleam_ffi.mjs", "binary_at")
fn binary_at(bin: BitArray, pos: Int) -> Int

fn unfilter_bpp1_f1(
  row: BitArray,
  prior: BitArray,
  offset: Int,
  y1: Int,
  w1: Int,
  acc: BitArray,
) -> BitArray {
  case row {
    <<x1:8, rest_row:bits>> -> {
      let z1 = 0
      let v1 = int.bitwise_and(x1 + y1, 255)
      unfilter_bpp1_f1(rest_row, prior, offset + 1, v1, z1, <<acc:bits, v1:8>>)
    }
    _ -> acc
  }
}

fn unfilter_bpp2_f1(
  row: BitArray,
  prior: BitArray,
  offset: Int,
  y1: Int,
  w1: Int,
  y2: Int,
  w2: Int,
  acc: BitArray,
) -> BitArray {
  case row {
    <<x1:8, x2:8, rest_row:bits>> -> {
      let z1 = 0
      let z2 = 0
      let v1 = int.bitwise_and(x1 + y1, 255)
      let v2 = int.bitwise_and(x2 + y2, 255)
      unfilter_bpp2_f1(rest_row, prior, offset + 2, v1, z1, v2, z2, <<
        acc:bits,
        v1:8,
        v2:8,
      >>)
    }
    _ -> acc
  }
}

fn unfilter_bpp3_f1(
  row: BitArray,
  prior: BitArray,
  offset: Int,
  y1: Int,
  w1: Int,
  y2: Int,
  w2: Int,
  y3: Int,
  w3: Int,
  acc: BitArray,
) -> BitArray {
  case row {
    <<x1:8, x2:8, x3:8, rest_row:bits>> -> {
      let z1 = 0
      let z2 = 0
      let z3 = 0
      let v1 = int.bitwise_and(x1 + y1, 255)
      let v2 = int.bitwise_and(x2 + y2, 255)
      let v3 = int.bitwise_and(x3 + y3, 255)
      unfilter_bpp3_f1(rest_row, prior, offset + 3, v1, z1, v2, z2, v3, z3, <<
        acc:bits,
        v1:8,
        v2:8,
        v3:8,
      >>)
    }
    _ -> acc
  }
}

fn unfilter_bpp4_f1(
  row: BitArray,
  prior: BitArray,
  offset: Int,
  y1: Int,
  w1: Int,
  y2: Int,
  w2: Int,
  y3: Int,
  w3: Int,
  y4: Int,
  w4: Int,
  acc: BitArray,
) -> BitArray {
  case row {
    <<x1:8, x2:8, x3:8, x4:8, rest_row:bits>> -> {
      let z1 = 0
      let z2 = 0
      let z3 = 0
      let z4 = 0
      let v1 = int.bitwise_and(x1 + y1, 255)
      let v2 = int.bitwise_and(x2 + y2, 255)
      let v3 = int.bitwise_and(x3 + y3, 255)
      let v4 = int.bitwise_and(x4 + y4, 255)
      unfilter_bpp4_f1(
        rest_row,
        prior,
        offset + 4,
        v1,
        z1,
        v2,
        z2,
        v3,
        z3,
        v4,
        z4,
        <<acc:bits, v1:8, v2:8, v3:8, v4:8>>,
      )
    }
    _ -> acc
  }
}

fn unfilter_bpp6_f1(
  row: BitArray,
  prior: BitArray,
  offset: Int,
  y1: Int,
  w1: Int,
  y2: Int,
  w2: Int,
  y3: Int,
  w3: Int,
  y4: Int,
  w4: Int,
  y5: Int,
  w5: Int,
  y6: Int,
  w6: Int,
  acc: BitArray,
) -> BitArray {
  case row {
    <<x1:8, x2:8, x3:8, x4:8, x5:8, x6:8, rest_row:bits>> -> {
      let z1 = 0
      let z2 = 0
      let z3 = 0
      let z4 = 0
      let z5 = 0
      let z6 = 0
      let v1 = int.bitwise_and(x1 + y1, 255)
      let v2 = int.bitwise_and(x2 + y2, 255)
      let v3 = int.bitwise_and(x3 + y3, 255)
      let v4 = int.bitwise_and(x4 + y4, 255)
      let v5 = int.bitwise_and(x5 + y5, 255)
      let v6 = int.bitwise_and(x6 + y6, 255)
      unfilter_bpp6_f1(
        rest_row,
        prior,
        offset + 6,
        v1,
        z1,
        v2,
        z2,
        v3,
        z3,
        v4,
        z4,
        v5,
        z5,
        v6,
        z6,
        <<acc:bits, v1:8, v2:8, v3:8, v4:8, v5:8, v6:8>>,
      )
    }
    _ -> acc
  }
}

fn unfilter_bpp8_f1(
  row: BitArray,
  prior: BitArray,
  offset: Int,
  y1: Int,
  w1: Int,
  y2: Int,
  w2: Int,
  y3: Int,
  w3: Int,
  y4: Int,
  w4: Int,
  y5: Int,
  w5: Int,
  y6: Int,
  w6: Int,
  y7: Int,
  w7: Int,
  y8: Int,
  w8: Int,
  acc: BitArray,
) -> BitArray {
  case row {
    <<x1:8, x2:8, x3:8, x4:8, x5:8, x6:8, x7:8, x8:8, rest_row:bits>> -> {
      let z1 = 0
      let z2 = 0
      let z3 = 0
      let z4 = 0
      let z5 = 0
      let z6 = 0
      let z7 = 0
      let z8 = 0
      let v1 = int.bitwise_and(x1 + y1, 255)
      let v2 = int.bitwise_and(x2 + y2, 255)
      let v3 = int.bitwise_and(x3 + y3, 255)
      let v4 = int.bitwise_and(x4 + y4, 255)
      let v5 = int.bitwise_and(x5 + y5, 255)
      let v6 = int.bitwise_and(x6 + y6, 255)
      let v7 = int.bitwise_and(x7 + y7, 255)
      let v8 = int.bitwise_and(x8 + y8, 255)
      unfilter_bpp8_f1(
        rest_row,
        prior,
        offset + 8,
        v1,
        z1,
        v2,
        z2,
        v3,
        z3,
        v4,
        z4,
        v5,
        z5,
        v6,
        z6,
        v7,
        z7,
        v8,
        z8,
        <<acc:bits, v1:8, v2:8, v3:8, v4:8, v5:8, v6:8, v7:8, v8:8>>,
      )
    }
    _ -> acc
  }
}

fn unfilter_bpp1_f2(
  row: BitArray,
  prior: BitArray,
  offset: Int,
  y1: Int,
  w1: Int,
  acc: BitArray,
) -> BitArray {
  case row {
    <<x1:8, rest_row:bits>> -> {
      let z1 = binary_at(prior, offset + 0)
      let v1 = int.bitwise_and(x1 + z1, 255)
      unfilter_bpp1_f2(rest_row, prior, offset + 1, v1, z1, <<acc:bits, v1:8>>)
    }
    _ -> acc
  }
}

fn unfilter_bpp2_f2(
  row: BitArray,
  prior: BitArray,
  offset: Int,
  y1: Int,
  w1: Int,
  y2: Int,
  w2: Int,
  acc: BitArray,
) -> BitArray {
  case row {
    <<x1:8, x2:8, rest_row:bits>> -> {
      let z1 = binary_at(prior, offset + 0)
      let z2 = binary_at(prior, offset + 1)
      let v1 = int.bitwise_and(x1 + z1, 255)
      let v2 = int.bitwise_and(x2 + z2, 255)
      unfilter_bpp2_f2(rest_row, prior, offset + 2, v1, z1, v2, z2, <<
        acc:bits,
        v1:8,
        v2:8,
      >>)
    }
    _ -> acc
  }
}

fn unfilter_bpp3_f2(
  row: BitArray,
  prior: BitArray,
  offset: Int,
  y1: Int,
  w1: Int,
  y2: Int,
  w2: Int,
  y3: Int,
  w3: Int,
  acc: BitArray,
) -> BitArray {
  case row {
    <<x1:8, x2:8, x3:8, rest_row:bits>> -> {
      let z1 = binary_at(prior, offset + 0)
      let z2 = binary_at(prior, offset + 1)
      let z3 = binary_at(prior, offset + 2)
      let v1 = int.bitwise_and(x1 + z1, 255)
      let v2 = int.bitwise_and(x2 + z2, 255)
      let v3 = int.bitwise_and(x3 + z3, 255)
      unfilter_bpp3_f2(rest_row, prior, offset + 3, v1, z1, v2, z2, v3, z3, <<
        acc:bits,
        v1:8,
        v2:8,
        v3:8,
      >>)
    }
    _ -> acc
  }
}

fn unfilter_bpp4_f2(
  row: BitArray,
  prior: BitArray,
  offset: Int,
  y1: Int,
  w1: Int,
  y2: Int,
  w2: Int,
  y3: Int,
  w3: Int,
  y4: Int,
  w4: Int,
  acc: BitArray,
) -> BitArray {
  case row {
    <<x1:8, x2:8, x3:8, x4:8, rest_row:bits>> -> {
      let z1 = binary_at(prior, offset + 0)
      let z2 = binary_at(prior, offset + 1)
      let z3 = binary_at(prior, offset + 2)
      let z4 = binary_at(prior, offset + 3)
      let v1 = int.bitwise_and(x1 + z1, 255)
      let v2 = int.bitwise_and(x2 + z2, 255)
      let v3 = int.bitwise_and(x3 + z3, 255)
      let v4 = int.bitwise_and(x4 + z4, 255)
      unfilter_bpp4_f2(
        rest_row,
        prior,
        offset + 4,
        v1,
        z1,
        v2,
        z2,
        v3,
        z3,
        v4,
        z4,
        <<acc:bits, v1:8, v2:8, v3:8, v4:8>>,
      )
    }
    _ -> acc
  }
}

fn unfilter_bpp6_f2(
  row: BitArray,
  prior: BitArray,
  offset: Int,
  y1: Int,
  w1: Int,
  y2: Int,
  w2: Int,
  y3: Int,
  w3: Int,
  y4: Int,
  w4: Int,
  y5: Int,
  w5: Int,
  y6: Int,
  w6: Int,
  acc: BitArray,
) -> BitArray {
  case row {
    <<x1:8, x2:8, x3:8, x4:8, x5:8, x6:8, rest_row:bits>> -> {
      let z1 = binary_at(prior, offset + 0)
      let z2 = binary_at(prior, offset + 1)
      let z3 = binary_at(prior, offset + 2)
      let z4 = binary_at(prior, offset + 3)
      let z5 = binary_at(prior, offset + 4)
      let z6 = binary_at(prior, offset + 5)
      let v1 = int.bitwise_and(x1 + z1, 255)
      let v2 = int.bitwise_and(x2 + z2, 255)
      let v3 = int.bitwise_and(x3 + z3, 255)
      let v4 = int.bitwise_and(x4 + z4, 255)
      let v5 = int.bitwise_and(x5 + z5, 255)
      let v6 = int.bitwise_and(x6 + z6, 255)
      unfilter_bpp6_f2(
        rest_row,
        prior,
        offset + 6,
        v1,
        z1,
        v2,
        z2,
        v3,
        z3,
        v4,
        z4,
        v5,
        z5,
        v6,
        z6,
        <<acc:bits, v1:8, v2:8, v3:8, v4:8, v5:8, v6:8>>,
      )
    }
    _ -> acc
  }
}

fn unfilter_bpp8_f2(
  row: BitArray,
  prior: BitArray,
  offset: Int,
  y1: Int,
  w1: Int,
  y2: Int,
  w2: Int,
  y3: Int,
  w3: Int,
  y4: Int,
  w4: Int,
  y5: Int,
  w5: Int,
  y6: Int,
  w6: Int,
  y7: Int,
  w7: Int,
  y8: Int,
  w8: Int,
  acc: BitArray,
) -> BitArray {
  case row {
    <<x1:8, x2:8, x3:8, x4:8, x5:8, x6:8, x7:8, x8:8, rest_row:bits>> -> {
      let z1 = binary_at(prior, offset + 0)
      let z2 = binary_at(prior, offset + 1)
      let z3 = binary_at(prior, offset + 2)
      let z4 = binary_at(prior, offset + 3)
      let z5 = binary_at(prior, offset + 4)
      let z6 = binary_at(prior, offset + 5)
      let z7 = binary_at(prior, offset + 6)
      let z8 = binary_at(prior, offset + 7)
      let v1 = int.bitwise_and(x1 + z1, 255)
      let v2 = int.bitwise_and(x2 + z2, 255)
      let v3 = int.bitwise_and(x3 + z3, 255)
      let v4 = int.bitwise_and(x4 + z4, 255)
      let v5 = int.bitwise_and(x5 + z5, 255)
      let v6 = int.bitwise_and(x6 + z6, 255)
      let v7 = int.bitwise_and(x7 + z7, 255)
      let v8 = int.bitwise_and(x8 + z8, 255)
      unfilter_bpp8_f2(
        rest_row,
        prior,
        offset + 8,
        v1,
        z1,
        v2,
        z2,
        v3,
        z3,
        v4,
        z4,
        v5,
        z5,
        v6,
        z6,
        v7,
        z7,
        v8,
        z8,
        <<acc:bits, v1:8, v2:8, v3:8, v4:8, v5:8, v6:8, v7:8, v8:8>>,
      )
    }
    _ -> acc
  }
}

fn unfilter_bpp1_f3(
  row: BitArray,
  prior: BitArray,
  offset: Int,
  y1: Int,
  w1: Int,
  acc: BitArray,
) -> BitArray {
  case row {
    <<x1:8, rest_row:bits>> -> {
      let z1 = binary_at(prior, offset + 0)
      let v1 = int.bitwise_and(x1 + { y1 + z1 } / 2, 255)
      unfilter_bpp1_f3(rest_row, prior, offset + 1, v1, z1, <<acc:bits, v1:8>>)
    }
    _ -> acc
  }
}

fn unfilter_bpp2_f3(
  row: BitArray,
  prior: BitArray,
  offset: Int,
  y1: Int,
  w1: Int,
  y2: Int,
  w2: Int,
  acc: BitArray,
) -> BitArray {
  case row {
    <<x1:8, x2:8, rest_row:bits>> -> {
      let z1 = binary_at(prior, offset + 0)
      let z2 = binary_at(prior, offset + 1)
      let v1 = int.bitwise_and(x1 + { y1 + z1 } / 2, 255)
      let v2 = int.bitwise_and(x2 + { y2 + z2 } / 2, 255)
      unfilter_bpp2_f3(rest_row, prior, offset + 2, v1, z1, v2, z2, <<
        acc:bits,
        v1:8,
        v2:8,
      >>)
    }
    _ -> acc
  }
}

fn unfilter_bpp3_f3(
  row: BitArray,
  prior: BitArray,
  offset: Int,
  y1: Int,
  w1: Int,
  y2: Int,
  w2: Int,
  y3: Int,
  w3: Int,
  acc: BitArray,
) -> BitArray {
  case row {
    <<x1:8, x2:8, x3:8, rest_row:bits>> -> {
      let z1 = binary_at(prior, offset + 0)
      let z2 = binary_at(prior, offset + 1)
      let z3 = binary_at(prior, offset + 2)
      let v1 = int.bitwise_and(x1 + { y1 + z1 } / 2, 255)
      let v2 = int.bitwise_and(x2 + { y2 + z2 } / 2, 255)
      let v3 = int.bitwise_and(x3 + { y3 + z3 } / 2, 255)
      unfilter_bpp3_f3(rest_row, prior, offset + 3, v1, z1, v2, z2, v3, z3, <<
        acc:bits,
        v1:8,
        v2:8,
        v3:8,
      >>)
    }
    _ -> acc
  }
}

fn unfilter_bpp4_f3(
  row: BitArray,
  prior: BitArray,
  offset: Int,
  y1: Int,
  w1: Int,
  y2: Int,
  w2: Int,
  y3: Int,
  w3: Int,
  y4: Int,
  w4: Int,
  acc: BitArray,
) -> BitArray {
  case row {
    <<x1:8, x2:8, x3:8, x4:8, rest_row:bits>> -> {
      let z1 = binary_at(prior, offset + 0)
      let z2 = binary_at(prior, offset + 1)
      let z3 = binary_at(prior, offset + 2)
      let z4 = binary_at(prior, offset + 3)
      let v1 = int.bitwise_and(x1 + { y1 + z1 } / 2, 255)
      let v2 = int.bitwise_and(x2 + { y2 + z2 } / 2, 255)
      let v3 = int.bitwise_and(x3 + { y3 + z3 } / 2, 255)
      let v4 = int.bitwise_and(x4 + { y4 + z4 } / 2, 255)
      unfilter_bpp4_f3(
        rest_row,
        prior,
        offset + 4,
        v1,
        z1,
        v2,
        z2,
        v3,
        z3,
        v4,
        z4,
        <<acc:bits, v1:8, v2:8, v3:8, v4:8>>,
      )
    }
    _ -> acc
  }
}

fn unfilter_bpp6_f3(
  row: BitArray,
  prior: BitArray,
  offset: Int,
  y1: Int,
  w1: Int,
  y2: Int,
  w2: Int,
  y3: Int,
  w3: Int,
  y4: Int,
  w4: Int,
  y5: Int,
  w5: Int,
  y6: Int,
  w6: Int,
  acc: BitArray,
) -> BitArray {
  case row {
    <<x1:8, x2:8, x3:8, x4:8, x5:8, x6:8, rest_row:bits>> -> {
      let z1 = binary_at(prior, offset + 0)
      let z2 = binary_at(prior, offset + 1)
      let z3 = binary_at(prior, offset + 2)
      let z4 = binary_at(prior, offset + 3)
      let z5 = binary_at(prior, offset + 4)
      let z6 = binary_at(prior, offset + 5)
      let v1 = int.bitwise_and(x1 + { y1 + z1 } / 2, 255)
      let v2 = int.bitwise_and(x2 + { y2 + z2 } / 2, 255)
      let v3 = int.bitwise_and(x3 + { y3 + z3 } / 2, 255)
      let v4 = int.bitwise_and(x4 + { y4 + z4 } / 2, 255)
      let v5 = int.bitwise_and(x5 + { y5 + z5 } / 2, 255)
      let v6 = int.bitwise_and(x6 + { y6 + z6 } / 2, 255)
      unfilter_bpp6_f3(
        rest_row,
        prior,
        offset + 6,
        v1,
        z1,
        v2,
        z2,
        v3,
        z3,
        v4,
        z4,
        v5,
        z5,
        v6,
        z6,
        <<acc:bits, v1:8, v2:8, v3:8, v4:8, v5:8, v6:8>>,
      )
    }
    _ -> acc
  }
}

fn unfilter_bpp8_f3(
  row: BitArray,
  prior: BitArray,
  offset: Int,
  y1: Int,
  w1: Int,
  y2: Int,
  w2: Int,
  y3: Int,
  w3: Int,
  y4: Int,
  w4: Int,
  y5: Int,
  w5: Int,
  y6: Int,
  w6: Int,
  y7: Int,
  w7: Int,
  y8: Int,
  w8: Int,
  acc: BitArray,
) -> BitArray {
  case row {
    <<x1:8, x2:8, x3:8, x4:8, x5:8, x6:8, x7:8, x8:8, rest_row:bits>> -> {
      let z1 = binary_at(prior, offset + 0)
      let z2 = binary_at(prior, offset + 1)
      let z3 = binary_at(prior, offset + 2)
      let z4 = binary_at(prior, offset + 3)
      let z5 = binary_at(prior, offset + 4)
      let z6 = binary_at(prior, offset + 5)
      let z7 = binary_at(prior, offset + 6)
      let z8 = binary_at(prior, offset + 7)
      let v1 = int.bitwise_and(x1 + { y1 + z1 } / 2, 255)
      let v2 = int.bitwise_and(x2 + { y2 + z2 } / 2, 255)
      let v3 = int.bitwise_and(x3 + { y3 + z3 } / 2, 255)
      let v4 = int.bitwise_and(x4 + { y4 + z4 } / 2, 255)
      let v5 = int.bitwise_and(x5 + { y5 + z5 } / 2, 255)
      let v6 = int.bitwise_and(x6 + { y6 + z6 } / 2, 255)
      let v7 = int.bitwise_and(x7 + { y7 + z7 } / 2, 255)
      let v8 = int.bitwise_and(x8 + { y8 + z8 } / 2, 255)
      unfilter_bpp8_f3(
        rest_row,
        prior,
        offset + 8,
        v1,
        z1,
        v2,
        z2,
        v3,
        z3,
        v4,
        z4,
        v5,
        z5,
        v6,
        z6,
        v7,
        z7,
        v8,
        z8,
        <<acc:bits, v1:8, v2:8, v3:8, v4:8, v5:8, v6:8, v7:8, v8:8>>,
      )
    }
    _ -> acc
  }
}

fn unfilter_bpp1_f4(
  row: BitArray,
  prior: BitArray,
  offset: Int,
  y1: Int,
  w1: Int,
  acc: BitArray,
) -> BitArray {
  case row {
    <<x1:8, rest_row:bits>> -> {
      let z1 = binary_at(prior, offset + 0)
      let p1 = y1 + z1 - w1
      let px1 = int.absolute_value(p1 - y1)
      let py1 = int.absolute_value(p1 - z1)
      let pz1 = int.absolute_value(p1 - w1)
      let v1 = case Nil {
        _ if px1 <= py1 && px1 <= pz1 -> int.bitwise_and(x1 + y1, 255)
        _ if py1 <= pz1 -> int.bitwise_and(x1 + z1, 255)
        _ -> int.bitwise_and(x1 + w1, 255)
      }
      unfilter_bpp1_f4(rest_row, prior, offset + 1, v1, z1, <<acc:bits, v1:8>>)
    }
    _ -> acc
  }
}

fn unfilter_bpp2_f4(
  row: BitArray,
  prior: BitArray,
  offset: Int,
  y1: Int,
  w1: Int,
  y2: Int,
  w2: Int,
  acc: BitArray,
) -> BitArray {
  case row {
    <<x1:8, x2:8, rest_row:bits>> -> {
      let z1 = binary_at(prior, offset + 0)
      let z2 = binary_at(prior, offset + 1)
      let p1 = y1 + z1 - w1
      let px1 = int.absolute_value(p1 - y1)
      let py1 = int.absolute_value(p1 - z1)
      let pz1 = int.absolute_value(p1 - w1)
      let v1 = case Nil {
        _ if px1 <= py1 && px1 <= pz1 -> int.bitwise_and(x1 + y1, 255)
        _ if py1 <= pz1 -> int.bitwise_and(x1 + z1, 255)
        _ -> int.bitwise_and(x1 + w1, 255)
      }
      let p2 = y2 + z2 - w2
      let px2 = int.absolute_value(p2 - y2)
      let py2 = int.absolute_value(p2 - z2)
      let pz2 = int.absolute_value(p2 - w2)
      let v2 = case Nil {
        _ if px2 <= py2 && px2 <= pz2 -> int.bitwise_and(x2 + y2, 255)
        _ if py2 <= pz2 -> int.bitwise_and(x2 + z2, 255)
        _ -> int.bitwise_and(x2 + w2, 255)
      }
      unfilter_bpp2_f4(rest_row, prior, offset + 2, v1, z1, v2, z2, <<
        acc:bits,
        v1:8,
        v2:8,
      >>)
    }
    _ -> acc
  }
}

fn unfilter_bpp3_f4(
  row: BitArray,
  prior: BitArray,
  offset: Int,
  y1: Int,
  w1: Int,
  y2: Int,
  w2: Int,
  y3: Int,
  w3: Int,
  acc: BitArray,
) -> BitArray {
  case row {
    <<x1:8, x2:8, x3:8, rest_row:bits>> -> {
      let z1 = binary_at(prior, offset + 0)
      let z2 = binary_at(prior, offset + 1)
      let z3 = binary_at(prior, offset + 2)
      let p1 = y1 + z1 - w1
      let px1 = int.absolute_value(p1 - y1)
      let py1 = int.absolute_value(p1 - z1)
      let pz1 = int.absolute_value(p1 - w1)
      let v1 = case Nil {
        _ if px1 <= py1 && px1 <= pz1 -> int.bitwise_and(x1 + y1, 255)
        _ if py1 <= pz1 -> int.bitwise_and(x1 + z1, 255)
        _ -> int.bitwise_and(x1 + w1, 255)
      }
      let p2 = y2 + z2 - w2
      let px2 = int.absolute_value(p2 - y2)
      let py2 = int.absolute_value(p2 - z2)
      let pz2 = int.absolute_value(p2 - w2)
      let v2 = case Nil {
        _ if px2 <= py2 && px2 <= pz2 -> int.bitwise_and(x2 + y2, 255)
        _ if py2 <= pz2 -> int.bitwise_and(x2 + z2, 255)
        _ -> int.bitwise_and(x2 + w2, 255)
      }
      let p3 = y3 + z3 - w3
      let px3 = int.absolute_value(p3 - y3)
      let py3 = int.absolute_value(p3 - z3)
      let pz3 = int.absolute_value(p3 - w3)
      let v3 = case Nil {
        _ if px3 <= py3 && px3 <= pz3 -> int.bitwise_and(x3 + y3, 255)
        _ if py3 <= pz3 -> int.bitwise_and(x3 + z3, 255)
        _ -> int.bitwise_and(x3 + w3, 255)
      }
      unfilter_bpp3_f4(rest_row, prior, offset + 3, v1, z1, v2, z2, v3, z3, <<
        acc:bits,
        v1:8,
        v2:8,
        v3:8,
      >>)
    }
    _ -> acc
  }
}

fn unfilter_bpp4_f4(
  row: BitArray,
  prior: BitArray,
  offset: Int,
  y1: Int,
  w1: Int,
  y2: Int,
  w2: Int,
  y3: Int,
  w3: Int,
  y4: Int,
  w4: Int,
  acc: BitArray,
) -> BitArray {
  case row {
    <<x1:8, x2:8, x3:8, x4:8, rest_row:bits>> -> {
      let z1 = binary_at(prior, offset + 0)
      let z2 = binary_at(prior, offset + 1)
      let z3 = binary_at(prior, offset + 2)
      let z4 = binary_at(prior, offset + 3)
      let p1 = y1 + z1 - w1
      let px1 = int.absolute_value(p1 - y1)
      let py1 = int.absolute_value(p1 - z1)
      let pz1 = int.absolute_value(p1 - w1)
      let v1 = case Nil {
        _ if px1 <= py1 && px1 <= pz1 -> int.bitwise_and(x1 + y1, 255)
        _ if py1 <= pz1 -> int.bitwise_and(x1 + z1, 255)
        _ -> int.bitwise_and(x1 + w1, 255)
      }
      let p2 = y2 + z2 - w2
      let px2 = int.absolute_value(p2 - y2)
      let py2 = int.absolute_value(p2 - z2)
      let pz2 = int.absolute_value(p2 - w2)
      let v2 = case Nil {
        _ if px2 <= py2 && px2 <= pz2 -> int.bitwise_and(x2 + y2, 255)
        _ if py2 <= pz2 -> int.bitwise_and(x2 + z2, 255)
        _ -> int.bitwise_and(x2 + w2, 255)
      }
      let p3 = y3 + z3 - w3
      let px3 = int.absolute_value(p3 - y3)
      let py3 = int.absolute_value(p3 - z3)
      let pz3 = int.absolute_value(p3 - w3)
      let v3 = case Nil {
        _ if px3 <= py3 && px3 <= pz3 -> int.bitwise_and(x3 + y3, 255)
        _ if py3 <= pz3 -> int.bitwise_and(x3 + z3, 255)
        _ -> int.bitwise_and(x3 + w3, 255)
      }
      let p4 = y4 + z4 - w4
      let px4 = int.absolute_value(p4 - y4)
      let py4 = int.absolute_value(p4 - z4)
      let pz4 = int.absolute_value(p4 - w4)
      let v4 = case Nil {
        _ if px4 <= py4 && px4 <= pz4 -> int.bitwise_and(x4 + y4, 255)
        _ if py4 <= pz4 -> int.bitwise_and(x4 + z4, 255)
        _ -> int.bitwise_and(x4 + w4, 255)
      }
      unfilter_bpp4_f4(
        rest_row,
        prior,
        offset + 4,
        v1,
        z1,
        v2,
        z2,
        v3,
        z3,
        v4,
        z4,
        <<acc:bits, v1:8, v2:8, v3:8, v4:8>>,
      )
    }
    _ -> acc
  }
}

fn unfilter_bpp6_f4(
  row: BitArray,
  prior: BitArray,
  offset: Int,
  y1: Int,
  w1: Int,
  y2: Int,
  w2: Int,
  y3: Int,
  w3: Int,
  y4: Int,
  w4: Int,
  y5: Int,
  w5: Int,
  y6: Int,
  w6: Int,
  acc: BitArray,
) -> BitArray {
  case row {
    <<x1:8, x2:8, x3:8, x4:8, x5:8, x6:8, rest_row:bits>> -> {
      let z1 = binary_at(prior, offset + 0)
      let z2 = binary_at(prior, offset + 1)
      let z3 = binary_at(prior, offset + 2)
      let z4 = binary_at(prior, offset + 3)
      let z5 = binary_at(prior, offset + 4)
      let z6 = binary_at(prior, offset + 5)
      let p1 = y1 + z1 - w1
      let px1 = int.absolute_value(p1 - y1)
      let py1 = int.absolute_value(p1 - z1)
      let pz1 = int.absolute_value(p1 - w1)
      let v1 = case Nil {
        _ if px1 <= py1 && px1 <= pz1 -> int.bitwise_and(x1 + y1, 255)
        _ if py1 <= pz1 -> int.bitwise_and(x1 + z1, 255)
        _ -> int.bitwise_and(x1 + w1, 255)
      }
      let p2 = y2 + z2 - w2
      let px2 = int.absolute_value(p2 - y2)
      let py2 = int.absolute_value(p2 - z2)
      let pz2 = int.absolute_value(p2 - w2)
      let v2 = case Nil {
        _ if px2 <= py2 && px2 <= pz2 -> int.bitwise_and(x2 + y2, 255)
        _ if py2 <= pz2 -> int.bitwise_and(x2 + z2, 255)
        _ -> int.bitwise_and(x2 + w2, 255)
      }
      let p3 = y3 + z3 - w3
      let px3 = int.absolute_value(p3 - y3)
      let py3 = int.absolute_value(p3 - z3)
      let pz3 = int.absolute_value(p3 - w3)
      let v3 = case Nil {
        _ if px3 <= py3 && px3 <= pz3 -> int.bitwise_and(x3 + y3, 255)
        _ if py3 <= pz3 -> int.bitwise_and(x3 + z3, 255)
        _ -> int.bitwise_and(x3 + w3, 255)
      }
      let p4 = y4 + z4 - w4
      let px4 = int.absolute_value(p4 - y4)
      let py4 = int.absolute_value(p4 - z4)
      let pz4 = int.absolute_value(p4 - w4)
      let v4 = case Nil {
        _ if px4 <= py4 && px4 <= pz4 -> int.bitwise_and(x4 + y4, 255)
        _ if py4 <= pz4 -> int.bitwise_and(x4 + z4, 255)
        _ -> int.bitwise_and(x4 + w4, 255)
      }
      let p5 = y5 + z5 - w5
      let px5 = int.absolute_value(p5 - y5)
      let py5 = int.absolute_value(p5 - z5)
      let pz5 = int.absolute_value(p5 - w5)
      let v5 = case Nil {
        _ if px5 <= py5 && px5 <= pz5 -> int.bitwise_and(x5 + y5, 255)
        _ if py5 <= pz5 -> int.bitwise_and(x5 + z5, 255)
        _ -> int.bitwise_and(x5 + w5, 255)
      }
      let p6 = y6 + z6 - w6
      let px6 = int.absolute_value(p6 - y6)
      let py6 = int.absolute_value(p6 - z6)
      let pz6 = int.absolute_value(p6 - w6)
      let v6 = case Nil {
        _ if px6 <= py6 && px6 <= pz6 -> int.bitwise_and(x6 + y6, 255)
        _ if py6 <= pz6 -> int.bitwise_and(x6 + z6, 255)
        _ -> int.bitwise_and(x6 + w6, 255)
      }
      unfilter_bpp6_f4(
        rest_row,
        prior,
        offset + 6,
        v1,
        z1,
        v2,
        z2,
        v3,
        z3,
        v4,
        z4,
        v5,
        z5,
        v6,
        z6,
        <<acc:bits, v1:8, v2:8, v3:8, v4:8, v5:8, v6:8>>,
      )
    }
    _ -> acc
  }
}

fn unfilter_bpp8_f4(
  row: BitArray,
  prior: BitArray,
  offset: Int,
  y1: Int,
  w1: Int,
  y2: Int,
  w2: Int,
  y3: Int,
  w3: Int,
  y4: Int,
  w4: Int,
  y5: Int,
  w5: Int,
  y6: Int,
  w6: Int,
  y7: Int,
  w7: Int,
  y8: Int,
  w8: Int,
  acc: BitArray,
) -> BitArray {
  case row {
    <<x1:8, x2:8, x3:8, x4:8, x5:8, x6:8, x7:8, x8:8, rest_row:bits>> -> {
      let z1 = binary_at(prior, offset + 0)
      let z2 = binary_at(prior, offset + 1)
      let z3 = binary_at(prior, offset + 2)
      let z4 = binary_at(prior, offset + 3)
      let z5 = binary_at(prior, offset + 4)
      let z6 = binary_at(prior, offset + 5)
      let z7 = binary_at(prior, offset + 6)
      let z8 = binary_at(prior, offset + 7)
      let p1 = y1 + z1 - w1
      let px1 = int.absolute_value(p1 - y1)
      let py1 = int.absolute_value(p1 - z1)
      let pz1 = int.absolute_value(p1 - w1)
      let v1 = case Nil {
        _ if px1 <= py1 && px1 <= pz1 -> int.bitwise_and(x1 + y1, 255)
        _ if py1 <= pz1 -> int.bitwise_and(x1 + z1, 255)
        _ -> int.bitwise_and(x1 + w1, 255)
      }
      let p2 = y2 + z2 - w2
      let px2 = int.absolute_value(p2 - y2)
      let py2 = int.absolute_value(p2 - z2)
      let pz2 = int.absolute_value(p2 - w2)
      let v2 = case Nil {
        _ if px2 <= py2 && px2 <= pz2 -> int.bitwise_and(x2 + y2, 255)
        _ if py2 <= pz2 -> int.bitwise_and(x2 + z2, 255)
        _ -> int.bitwise_and(x2 + w2, 255)
      }
      let p3 = y3 + z3 - w3
      let px3 = int.absolute_value(p3 - y3)
      let py3 = int.absolute_value(p3 - z3)
      let pz3 = int.absolute_value(p3 - w3)
      let v3 = case Nil {
        _ if px3 <= py3 && px3 <= pz3 -> int.bitwise_and(x3 + y3, 255)
        _ if py3 <= pz3 -> int.bitwise_and(x3 + z3, 255)
        _ -> int.bitwise_and(x3 + w3, 255)
      }
      let p4 = y4 + z4 - w4
      let px4 = int.absolute_value(p4 - y4)
      let py4 = int.absolute_value(p4 - z4)
      let pz4 = int.absolute_value(p4 - w4)
      let v4 = case Nil {
        _ if px4 <= py4 && px4 <= pz4 -> int.bitwise_and(x4 + y4, 255)
        _ if py4 <= pz4 -> int.bitwise_and(x4 + z4, 255)
        _ -> int.bitwise_and(x4 + w4, 255)
      }
      let p5 = y5 + z5 - w5
      let px5 = int.absolute_value(p5 - y5)
      let py5 = int.absolute_value(p5 - z5)
      let pz5 = int.absolute_value(p5 - w5)
      let v5 = case Nil {
        _ if px5 <= py5 && px5 <= pz5 -> int.bitwise_and(x5 + y5, 255)
        _ if py5 <= pz5 -> int.bitwise_and(x5 + z5, 255)
        _ -> int.bitwise_and(x5 + w5, 255)
      }
      let p6 = y6 + z6 - w6
      let px6 = int.absolute_value(p6 - y6)
      let py6 = int.absolute_value(p6 - z6)
      let pz6 = int.absolute_value(p6 - w6)
      let v6 = case Nil {
        _ if px6 <= py6 && px6 <= pz6 -> int.bitwise_and(x6 + y6, 255)
        _ if py6 <= pz6 -> int.bitwise_and(x6 + z6, 255)
        _ -> int.bitwise_and(x6 + w6, 255)
      }
      let p7 = y7 + z7 - w7
      let px7 = int.absolute_value(p7 - y7)
      let py7 = int.absolute_value(p7 - z7)
      let pz7 = int.absolute_value(p7 - w7)
      let v7 = case Nil {
        _ if px7 <= py7 && px7 <= pz7 -> int.bitwise_and(x7 + y7, 255)
        _ if py7 <= pz7 -> int.bitwise_and(x7 + z7, 255)
        _ -> int.bitwise_and(x7 + w7, 255)
      }
      let p8 = y8 + z8 - w8
      let px8 = int.absolute_value(p8 - y8)
      let py8 = int.absolute_value(p8 - z8)
      let pz8 = int.absolute_value(p8 - w8)
      let v8 = case Nil {
        _ if px8 <= py8 && px8 <= pz8 -> int.bitwise_and(x8 + y8, 255)
        _ if py8 <= pz8 -> int.bitwise_and(x8 + z8, 255)
        _ -> int.bitwise_and(x8 + w8, 255)
      }
      unfilter_bpp8_f4(
        rest_row,
        prior,
        offset + 8,
        v1,
        z1,
        v2,
        z2,
        v3,
        z3,
        v4,
        z4,
        v5,
        z5,
        v6,
        z6,
        v7,
        z7,
        v8,
        z8,
        <<acc:bits, v1:8, v2:8, v3:8, v4:8, v5:8, v6:8, v7:8, v8:8>>,
      )
    }
    _ -> acc
  }
}

@external(javascript, "../pngleam_ffi.mjs", "unfilter_row")
fn unfilter_row(
  filter_type: Int,
  row: BitArray,
  prior: BitArray,
  bpp: Int,
) -> BitArray {
  case filter_type, bpp {
    1, 1 -> unfilter_bpp1_f1(row, prior, 0, 0, 0, <<>>)
    1, 2 -> unfilter_bpp2_f1(row, prior, 0, 0, 0, 0, 0, <<>>)
    1, 3 -> unfilter_bpp3_f1(row, prior, 0, 0, 0, 0, 0, 0, 0, <<>>)
    1, 4 -> unfilter_bpp4_f1(row, prior, 0, 0, 0, 0, 0, 0, 0, 0, 0, <<>>)
    1, 6 ->
      unfilter_bpp6_f1(row, prior, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, <<>>)
    1, 8 ->
      unfilter_bpp8_f1(
        row,
        prior,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        <<>>,
      )
    2, 1 -> unfilter_bpp1_f2(row, prior, 0, 0, 0, <<>>)
    2, 2 -> unfilter_bpp2_f2(row, prior, 0, 0, 0, 0, 0, <<>>)
    2, 3 -> unfilter_bpp3_f2(row, prior, 0, 0, 0, 0, 0, 0, 0, <<>>)
    2, 4 -> unfilter_bpp4_f2(row, prior, 0, 0, 0, 0, 0, 0, 0, 0, 0, <<>>)
    2, 6 ->
      unfilter_bpp6_f2(row, prior, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, <<>>)
    2, 8 ->
      unfilter_bpp8_f2(
        row,
        prior,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        <<>>,
      )
    3, 1 -> unfilter_bpp1_f3(row, prior, 0, 0, 0, <<>>)
    3, 2 -> unfilter_bpp2_f3(row, prior, 0, 0, 0, 0, 0, <<>>)
    3, 3 -> unfilter_bpp3_f3(row, prior, 0, 0, 0, 0, 0, 0, 0, <<>>)
    3, 4 -> unfilter_bpp4_f3(row, prior, 0, 0, 0, 0, 0, 0, 0, 0, 0, <<>>)
    3, 6 ->
      unfilter_bpp6_f3(row, prior, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, <<>>)
    3, 8 ->
      unfilter_bpp8_f3(
        row,
        prior,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        <<>>,
      )
    4, 1 -> unfilter_bpp1_f4(row, prior, 0, 0, 0, <<>>)
    4, 2 -> unfilter_bpp2_f4(row, prior, 0, 0, 0, 0, 0, <<>>)
    4, 3 -> unfilter_bpp3_f4(row, prior, 0, 0, 0, 0, 0, 0, 0, <<>>)
    4, 4 -> unfilter_bpp4_f4(row, prior, 0, 0, 0, 0, 0, 0, 0, 0, 0, <<>>)
    4, 6 ->
      unfilter_bpp6_f4(row, prior, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, <<>>)
    4, 8 ->
      unfilter_bpp8_f4(
        row,
        prior,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        0,
        <<>>,
      )
    _, _ -> <<>>
  }
}

pub fn previous_row(rows: List(BitArray), row_size: Int) -> BitArray {
  case rows {
    [] -> <<0:size(row_size * 8)>>
    [prev, ..] -> prev
  }
}

pub fn do_image_rows(
  data: BitArray,
  row_size: Int,
  bpp: Int,
  rows: List(BitArray),
) -> Result(List(BitArray), Error) {
  case data {
    <<>> -> Ok(list.reverse(rows))
    <<filter_type, row:bytes-size(row_size), data_rest:bits>> -> {
      let prior_row = previous_row(rows, row_size)
      let raw_row = case filter_type {
        0 -> row
        _ -> unfilter_row(filter_type, row, prior_row, bpp)
      }
      do_image_rows(data_rest, row_size, bpp, [raw_row, ..rows])
    }
    _ -> Error(InvalidRowData)
  }
}
