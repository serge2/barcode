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

-define(COLOR_TYPE_GRAYSCALE, 0).
-define(COLOR_TYPE_RGB, 2).
-define(COMPRESS_METHOD_DEFLATE, 0).
-define(FILTER_METHOD_0, 0).
-define(FILTER_TYPE_NONE, 0).
-define(FILTER_TYPE_SUB, 1).
-define(FILTER_TYPE_UP, 2).
-define(FILTER_TYPE_AVERAGE, 3).
-define(FILTER_TYPE_PAETH, 4).
-define(INTERLACE_METHOD_NONE, 0).
-define(INTERLACE_METHOD_ADAM7, 1).

-define(BIT_DEPTH, 1).
-define(COLOR_TYPE, ?COLOR_TYPE_GRAYSCALE).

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
    InvBitmap = inverse(Bitmap),

    MAGIC = <<137, 80, 78, 71, 13, 10, 26, 10>>,
    IHDR = png_chunk(<<"IHDR">>, create_header(#{width => Width,
                                                 height => Height,
                                                 bit_depth => ?BIT_DEPTH,
                                                 color_type => ?COLOR_TYPE})),
    IDAT = png_chunk(<<"IDAT">>, create_image_data(?COLOR_TYPE, ?BIT_DEPTH, InvBitmap, Width, Height)),
    IEND = png_chunk(<<"IEND">>, <<>>),
    <<MAGIC/binary, IHDR/binary, IDAT/binary, IEND/binary>>.


-spec encode(Coder, Options, Text) -> {Width, Height, BarCodeBitmap} | no_return() when
  Coder :: atom(), Options :: map(), Text :: binary(),
  Width::pos_integer(), Height :: pos_integer(), BarCodeBitmap :: bitstring().
encode(Coder, Options, Text) ->
    {Module, DefaultOptions} = proplists:get_value(Coder, ?CODERS),
    FullOptions = maps:merge(Options, DefaultOptions),
    apply(Module, encode, [Text, FullOptions]).


-spec inverse(bitstring()) -> bitstring().
inverse(Bits) ->
    << <<(1 - B):1>> || <<B:1>> <= Bits >>.

-spec png_chunk(Name :: <<_:32>>, Payload :: binary()) -> Chunk :: binary().
png_chunk(Name, Payload) ->
    Length = byte_size(Payload),
    CRC = erlang:crc32(<<Name/binary, Payload/binary>>),
    <<Length:32, Name/binary, Payload/binary, CRC:32>>.

-spec create_header(Params :: map()) -> binary().
create_header(#{width := Width, height := Height, bit_depth := BitDepth, color_type := ColorType} = Params) ->
    CompressionMethod = maps:get(compression_method, Params, ?COMPRESS_METHOD_DEFLATE),
    FilterMethod = maps:get(filter_method, Params, ?FILTER_METHOD_0),
    InterlaceMethod = maps:get(interlace_method, Params, ?INTERLACE_METHOD_NONE),
    <<Width:32, Height:32, BitDepth:8, ColorType:8, CompressionMethod:8, FilterMethod:8, InterlaceMethod:8>>.

-spec create_image_data(ColorType, BitDepth, BarCodeData, Width, Height) -> binary() when
    ColorType :: 0 | 2, BitDepth :: 1 | 2 | 4 | 8 | 16, BarCodeData :: bitstring(),
    Width :: pos_integer(), Height :: pos_integer().
create_image_data(ColorType, BitDepth, Bitmap, Width, Height) ->
    {Image, <<>>} =
        lists:foldl(fun(_, {ImageAcc, BitmapAcc}) ->
                            <<LineBitmap:Width/bits, NewBitmapAcc/bits>> = BitmapAcc,
                            Scanline = gen_scanline(ColorType, BitDepth, LineBitmap),
                            FilteredPixels = filter_scanline(Scanline),
                            {<<ImageAcc/binary, FilteredPixels/binary>>, NewBitmapAcc}
                     end, {<<>>, Bitmap}, lists:seq(1, Height)),
    zlib:compress(Image).

-spec padding(bitstring()) -> binary().
padding(Bits) ->
    TailSize = bit_size(Bits) rem 8,
    if TailSize == 0 -> Bits;
       true ->  << Bits/bits, 0:(8 - TailSize) >>
    end.

gen_scanline(?COLOR_TYPE_GRAYSCALE, BitDepth, Data) when
  BitDepth == 1; BitDepth == 2; BitDepth == 4; BitDepth == 8; BitDepth == 16 ->
HighValue = 1 bsl BitDepth - 1,
    padding(<< <<(V * HighValue):BitDepth>> || <<V:1>> <= Data>>);

gen_scanline(?COLOR_TYPE_RGB, BitDepth, Data) when
  BitDepth == 8; BitDepth == 16 ->
    HighValue = 1 bsl BitDepth - 1,
    << <<(V * HighValue):BitDepth, (V * HighValue):BitDepth, (V * HighValue):BitDepth >> || <<V:1>> <= Data>>.

filter_scanline(Scanline) ->
    <<?FILTER_TYPE_NONE:8, Scanline/binary>>.

