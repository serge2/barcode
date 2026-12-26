-module(png).

%% The PNG format, both ways round: a writer that turns a bitmap into a file
%% and a reader that turns a file back into pixels.  A tool, not a contract: it
%% knows about images and nothing about symbologies, so a symbol module hands
%% the writer whatever bitmap its symbol paints.

-export([bitmap_to_png/5,
         save/6,
         rgb_to_png/3,
         save_rgb/4,
         load/1]).

%% The color types this writer paints, and the sample depth of each of them.
%% The bitmap is one bit per module in both cases: a module of an rgb image
%% becomes the same sample written in the three channels.
-type color_type() :: grayscale | rgb.
-type bit_depth() :: 1 | 2 | 4 | 8 | 16.

%% The eight bytes every PNG file opens with, spelled out so the reader can
%% match them inline in a binary pattern.
-define(PNG_MAGIC, 137, 80, 78, 71, 13, 10, 26, 10).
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


%% An image the caller has painted itself: three 8-bit samples per pixel,
%% the rows in order, nothing between them.  A decorated symbol is such an
%% image — its shades come from the shapes it is drawn with, not from the
%% modules of the symbology, so the writer is handed the samples and asked
%% nothing about them.
-spec rgb_to_png(Width, Height, Samples) -> FileContent when
    Width :: pos_integer(), Height :: pos_integer(),
    Samples :: binary(), FileContent :: binary().
rgb_to_png(Width, Height, Samples) when byte_size(Samples) =:= Width * Height * 3 ->
    MAGIC = <<137, 80, 78, 71, 13, 10, 26, 10>>,
    IHDR = png_chunk(<<"IHDR">>, create_header(#{width => Width,
                                                 height => Height,
                                                 bit_depth => 8,
                                                 color_type => ?COLOR_TYPE_RGB})),
    IDAT = png_chunk(<<"IDAT">>, zlib:compress(scanlines(Samples, Width * 3, <<>>))),
    IEND = png_chunk(<<"IEND">>, <<>>),
    <<MAGIC/binary, IHDR/binary, IDAT/binary, IEND/binary>>;
rgb_to_png(Width, Height, Samples) ->
    error({png, {wrong_number_of_samples, Width, Height, byte_size(Samples)}}).


%% The filename comes first, as above.
-spec save_rgb(Filename, Width, Height, Samples) -> ok when
    Filename :: file:filename_all(), Width :: pos_integer(),
    Height :: pos_integer(), Samples :: binary().
save_rgb(Filename, Width, Height, Samples) ->
    ok = file:write_file(Filename, rgb_to_png(Width, Height, Samples)).


%% == The reader ==

%% Reads a PNG file and gives back its pixels: the width and the height, the
%% colour type and the sample depth named as the writer names them, and the
%% samples themselves with the row filters reversed, row by row.  A grayscale
%% sample is one byte and an rgb sample three, so a grayscale image holds
%% Width * Height bytes and an rgb image three times that.  Only the 8-bit,
%% non-interlaced grayscale and rgb images are read; any other form is an
%% error, as is a file that is not a PNG at all.
-spec load(Filename) -> {Width, Height, ColorType, BitDepth, Data} when
    Filename :: file:filename_all(), Width :: pos_integer(),
    Height :: pos_integer(), ColorType :: color_type(),
    BitDepth :: 8, Data :: binary().
load(Filename) ->
    {ok, Bin} = file:read_file(Filename),
    decode(Bin).

decode(<<?PNG_MAGIC, Rest/binary>>) ->
    {Width, Height, BitDepth, ColorType, Interlace, Idat} = header_and_idat(Rest),
    case {BitDepth, ColorType, Interlace} of
        {8, ?COLOR_TYPE_GRAYSCALE, ?INTERLACE_METHOD_NONE} ->
            pixels(zlib:uncompress(Idat), Width, Height, grayscale, 8, 1);
        {8, ?COLOR_TYPE_RGB, ?INTERLACE_METHOD_NONE} ->
            pixels(zlib:uncompress(Idat), Width, Height, rgb, 8, 3);
        Other ->
            error({png, {unsupported_format, Other}})
    end;
decode(Bin) ->
    error({png, {not_a_png, Bin}}).

%% The header is the first chunk and the image data the concatenation of the
%% idat chunks; every other chunk on the way is passed by.
-spec header_and_idat(binary()) ->
    {pos_integer(), pos_integer(), 0..255, 0..255, 0..255, binary()}.
header_and_idat(<<Length:32, Type:4/binary, Body/binary>>) ->
    <<"IHDR">> = Type,
    <<Header:Length/binary, _:32, Rest/binary>> = Body,
    <<Width:32, Height:32, BitDepth:8, ColorType:8,
      _Compression:8, _FilterMethod:8, Interlace:8>> = Header,
    {Width, Height, BitDepth, ColorType, Interlace, idat(Rest, <<>>)}.

-spec idat(binary(), binary()) -> binary().
idat(<<Length:32, Type:4/binary, Body/binary>>, Acc) ->
    <<Data:Length/binary, _:32, Rest/binary>> = Body,
    case Type of
        <<"IDAT">> -> idat(Rest, <<Acc/binary, Data/binary>>);
        <<"IEND">> -> Acc;
        _ -> idat(Rest, Acc)
    end;
idat(<<>>, Acc) ->
    Acc.

%% Reverses the filter of every row, each against the row above it, and hands
%% back the samples in order.
-spec pixels(binary(), pos_integer(), pos_integer(), color_type(), 8, pos_integer()) ->
    {pos_integer(), pos_integer(), color_type(), 8, binary()}.
pixels(Inflated, Width, Height, ColorType, BitDepth, Bpp) ->
    RowSize = Width * Bpp,
    Rows = unfilter(Inflated, RowSize, Height, Bpp, binary:copy(<<0>>, RowSize), []),
    {Width, Height, ColorType, BitDepth, iolist_to_binary(lists:reverse(Rows))}.

-spec unfilter(binary(), pos_integer(), non_neg_integer(), pos_integer(),
               binary(), [binary()]) -> [binary()].
unfilter(<<>>, _RowSize, 0, _Bpp, _Above, Acc) ->
    Acc;
unfilter(Data, RowSize, Height, Bpp, Above, Acc) ->
    <<Filter:8, Row:RowSize/binary, Rest/binary>> = Data,
    Rebuilt = rebuild(Filter, Row, Above, Bpp),
    unfilter(Rest, RowSize, Height - 1, Bpp, Rebuilt, [Rebuilt | Acc]).

%% Filter 0 leaves the row as it is.  The others rebuild each sample from the
%% filtered value and its neighbours: the sample to the left in this row, the
%% one above in the row above, and the one above to the left.
-spec rebuild(0..4, binary(), binary(), pos_integer()) -> binary().
rebuild(0, Row, _Above, _Bpp) ->
    Row;
rebuild(Filter, Row, Above, Bpp) ->
    rebuild_row(Filter, Row, Above, Bpp, 0, [], [], []).

-spec rebuild_row(1..4, binary(), binary(), pos_integer(), non_neg_integer(),
                  [0..255], [0..255], [0..255]) -> binary().
rebuild_row(_Filter, <<>>, _Above, _Bpp, _X, _Left, _Up, Acc) ->
    list_to_binary(lists:reverse(Acc));
rebuild_row(Filter, <<F:8, RestF/binary>>, Above, Bpp, X, LeftWin, UpWin, Acc) ->
    {Up, AboveRest} = above_sample(Above),
    Left = oldest(LeftWin, X, Bpp),
    UpLeft = oldest(UpWin, X, Bpp),
    Sample = filtered(Filter, F, Left, Up, UpLeft),
    rebuild_row(Filter, RestF, AboveRest, Bpp, X + 1,
                keep_window(LeftWin, Sample, Bpp),
                keep_window(UpWin, Up, Bpp),
                [Sample | Acc]).

-spec above_sample(binary()) -> {0..255, binary()}.
above_sample(<<A:8, Rest/binary>>) -> {A, Rest};
above_sample(<<>>) -> {0, <<>>}.

%% The oldest of the last Bpp samples kept, or 0 before the row has reached
%% that far, where there is no sample to the left or none above to the left.
-spec oldest([0..255], non_neg_integer(), pos_integer()) -> 0..255.
oldest(Win, X, Bpp) ->
    case X >= Bpp of
        true -> hd(Win);
        false -> 0
    end.

-spec keep_window([0..255], 0..255, pos_integer()) -> [0..255].
keep_window(Win, Sample, Bpp) ->
    case length(Win) >= Bpp of
        true -> tl(Win) ++ [Sample];
        false -> Win ++ [Sample]
    end.

-spec filtered(1..4, 0..255, 0..255, 0..255, 0..255) -> 0..255.
filtered(1, F, Left, _Up, _UpLeft) -> (F + Left) band 255;
filtered(2, F, _Left, Up, _UpLeft) -> (F + Up) band 255;
filtered(3, F, Left, Up, _UpLeft) -> (F + ((Left + Up) bsr 1)) band 255;
filtered(4, F, Left, Up, UpLeft) -> (F + paeth(Left, Up, UpLeft)) band 255.

%% The Paeth predictor: the neighbour closest to p = a + b - c, with the usual
%% tie-breaking.
-spec paeth(0..255, 0..255, 0..255) -> 0..255.
paeth(A, B, C) ->
    P = A + B - C,
    Pa = abs(P - A),
    Pb = abs(P - B),
    Pc = abs(P - C),
    if
        Pa =< Pb, Pa =< Pc -> A;
        Pb =< Pc -> B;
        true -> C
    end.


%% One filter byte of no filtering in front of every row of pixels.
-spec scanlines(binary(), pos_integer(), binary()) -> binary().
scanlines(<<>>, _RowSize, Acc) ->
    Acc;
scanlines(Rows, RowSize, Acc) ->
    <<Row:RowSize/binary, Rest/binary>> = Rows,
    scanlines(Rest, RowSize, <<Acc/binary, ?FILTER_TYPE_NONE:8, Row/binary>>).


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
