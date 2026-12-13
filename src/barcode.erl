-module(barcode).

-callback encode(Text, Options) -> {Width, Height, BarCodeBitmap} | no_return() when
  Text :: binary(), Options :: map(), Width::pos_integer(),
  Height :: pos_integer(), BarCodeBitmap :: bitstring().


-export([
         save_png/3,
         save_png/4,
         encode_to_png/2,
         encode_to_png/3
       ]).

-define(CODERS,
        [
         {code128,       {bar_code128, #{} } },
         {upc_a,         {bar_upc_a, #{} } },
         {ean13,         {bar_ean_13, #{} } },
         {ean8,          {bar_ean_8, #{} } },
         {code25std,     {bar_std_2_of_5, #{} } },
         {code25std_crc, {bar_std_2_of_5_crc, #{} } },
         {code25i,       {bar_interl_2_of_5, #{} } },
         {code25icrc,    {bar_interl_2_of_5_crc, #{} } },
         {itf14,         {bar_itf_14, #{} } },
         {pdf417,        {bar_pdf417, #{} } },
         {qrcode,        {bar_qrcode, #{} } }
        ]).

-spec save_png(Coder, Text, Filename) -> ok when
    Coder :: atom(), Text :: binary(), Filename :: file:filename_all().
save_png(Coder, Text, Filename) ->
    save_png(Coder, #{}, Text, Filename).

-spec save_png(Coder, Options, Text, Filename) -> ok when
    Coder :: atom(), Options :: map(), Text :: binary(), Filename :: file:filename_all().
save_png(Coder, Options, Text, Filename) ->
    {Width, Height, Bitmap} = encode(Coder, Options, Text),
    Image = encode_bitmap_to_png(Width, Height, Bitmap),
    ok = file:write_file(Filename, Image).

-spec encode_to_png(Coder, Text) -> Image when
   Coder :: atom(), Text :: binary(), Image :: binary().
encode_to_png(Coder, Text) ->
    encode_to_png(Coder, #{}, Text).

-spec encode_to_png(Coder, Options, Text) -> Image when
    Coder :: atom(), Options :: map(), Text :: binary(), Image :: binary().
encode_to_png(Coder, Options, Text) ->
    {Width, Height, Bitmap} = encode(Coder, Options, Text),
    encode_bitmap_to_png(Width, Height, Bitmap).


-spec encode_bitmap_to_png(Width, Height, Bitmap) -> FileContent  when
    Width :: pos_integer(), Height:: pos_integer(), Bitmap :: bitstring(),
    FileContent :: binary().
encode_bitmap_to_png(Width, Height, Bitmap) ->
    png:bitmap_to_png(Width, Height, Bitmap, grayscale, 1).


-spec encode(Coder, Options, Text) -> {Width, Height, BarCodeBitmap} | no_return() when
  Coder :: atom(), Options :: map(), Text :: binary(),
  Width::pos_integer(), Height :: pos_integer(), BarCodeBitmap :: bitstring().
encode(Coder, Options, Text) ->
    {Module, DefaultOptions} = proplists:get_value(Coder, ?CODERS),
    FullOptions = maps:merge(Options, DefaultOptions),
    apply(Module, encode, [Text, FullOptions]).
