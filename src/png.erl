-module(png).

%% The writer of the PNG format.  A tool, not a contract: it knows about
%% images and nothing about symbologies, so a symbol module hands it whatever
%% bitmap its symbol paints.

-export([bitmap_to_png/5,
         save/6]).

%% The color types this writer paints, and the sample depth of each of them.
%% The bitmap is one bit per module in both cases: a module of an rgb image
%% becomes the same sample written in the three channels.
-type color_type() :: grayscale | rgb.
-type bit_depth() :: 1 | 2 | 4 | 8 | 16.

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


-spec bitmap_to_png(Width, Height, Bitmap, ColorType, BitDepth) -> FileContent when
    Width :: pos_integer(), Height :: pos_integer(), Bitmap :: bitstring(),
    ColorType :: color_type(), BitDepth :: bit_depth(),
    FileContent :: binary().
bitmap_to_png(Width, Height, Bitmap, ColorType, BitDepth) ->
    check_color_type(ColorType, BitDepth),
    InvBitmap = inverse(Bitmap),

    MAGIC = <<137, 80, 78, 71, 13, 10, 26, 10>>,
    IHDR = png_chunk(<<"IHDR">>, create_header(#{width => Width,
                                                 height => Height,
                                                 bit_depth => BitDepth,
                                                 color_type => color_type_value(ColorType)})),
    IDAT = png_chunk(<<"IDAT">>, create_image_data(ColorType, BitDepth, InvBitmap, Width, Height)),
    IEND = png_chunk(<<"IEND">>, <<>>),
    <<MAGIC/binary, IHDR/binary, IDAT/binary, IEND/binary>>.


%% The filename comes first, as in file:write_file/2: the image it describes
%% is the payload of the call.
-spec save(Filename, Width, Height, Bitmap, ColorType, BitDepth) -> ok when
    Filename :: file:filename_all(), Width :: pos_integer(),
    Height :: pos_integer(), Bitmap :: bitstring(), ColorType :: color_type(),
    BitDepth :: bit_depth().
save(Filename, Width, Height, Bitmap, ColorType, BitDepth) ->
    ok = file:write_file(Filename,
                         bitmap_to_png(Width, Height, Bitmap, ColorType, BitDepth)).


%% The color type and its depth as the PNG header numbers them.
-spec color_type_value(color_type()) -> 0 | 2.
color_type_value(grayscale) -> ?COLOR_TYPE_GRAYSCALE;
color_type_value(rgb) -> ?COLOR_TYPE_RGB.


%% An rgb image of less than 8 bits per channel is not a thing, and the
%% writer does not invent one.
-spec check_color_type(color_type(), bit_depth()) -> ok.
check_color_type(grayscale, BitDepth)
  when BitDepth =:= 1; BitDepth =:= 2; BitDepth =:= 4;
       BitDepth =:= 8; BitDepth =:= 16 ->
    ok;
check_color_type(rgb, BitDepth)
  when BitDepth =:= 8; BitDepth =:= 16 ->
    ok;
check_color_type(ColorType, BitDepth) ->
    error({png, {invalid_color_type, ColorType, BitDepth}}).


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
    ColorType :: color_type(), BitDepth :: bit_depth(), BarCodeData :: bitstring(),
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

-spec gen_scanline(color_type(), bit_depth(), bitstring()) -> binary().
gen_scanline(grayscale, BitDepth, Data) when
  BitDepth == 1; BitDepth == 2; BitDepth == 4; BitDepth == 8; BitDepth == 16 ->
    HighValue = 1 bsl BitDepth - 1,
    padding(<< <<(V * HighValue):BitDepth>> || <<V:1>> <= Data>>);

gen_scanline(rgb, BitDepth, Data) when
  BitDepth == 8; BitDepth == 16 ->
    HighValue = 1 bsl BitDepth - 1,
    << <<(V * HighValue):BitDepth, (V * HighValue):BitDepth, (V * HighValue):BitDepth >> || <<V:1>> <= Data>>.

filter_scanline(Scanline) ->
    <<?FILTER_TYPE_NONE:8, Scanline/binary>>.
