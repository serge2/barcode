-module(pdf417_decor_SUITE).

%% The contract of the decorator: the picture it answers with is the symbol
%% it was painted from, scaled and colored.  The pixels are checked through
%% the grid they stand for, not through a reference image: the colors are a
%% matter of taste, the fidelity to the symbology is not.

-include_lib("stdlib/include/assert.hrl").

-export([all/0, suite/0,
         init_per_suite/1, end_per_suite/1,
         init_per_testcase/2, end_per_testcase/2]).

-export([picture_size/1,
         the_modules_keep_their_colors/1,
         the_colors_are_the_ones_named/1,
         the_decoration_reads_back/1,
         invalid_option/1,
         invalid_symbol/1]).

-spec all() -> [atom()].
all() -> [picture_size,
          the_modules_keep_their_colors,
          the_colors_are_the_ones_named,
          the_decoration_reads_back,
          invalid_option,
          invalid_symbol].

-spec suite() -> [[]].
suite() -> [].

-spec init_per_suite([tuple()]) -> [tuple()].
init_per_suite(Config) ->
    Config.

-spec end_per_suite([tuple()]) -> term().
end_per_suite(_Config) ->
    ok.

-spec init_per_testcase(atom(), [tuple()]) -> [tuple()].
init_per_testcase(_Case, Config) ->
    Config.

-spec end_per_testcase(atom(), [tuple()]) -> term().
end_per_testcase(_Case, _Config) ->
    ok.

%%% ===================================================================
%%% The contract
%%% ===================================================================

%% The picture is the symbol scaled: every module becomes a block of
%% `scale' by `scale' pixels, so the picture is that many times wider and
%% taller than the symbol.
picture_size(_Config) ->
    #{width := Width, height := Height, bitmap := _, info := _} = symbol(),
    lists:foreach(fun(Scale) ->
        {ImageWidth, ImageHeight, Samples} = paint(#{scale => Scale}),
        ?assertEqual({Width * Scale, Height * Scale}, {ImageWidth, ImageHeight}),
        ?assertEqual(ImageWidth * ImageHeight * 3, byte_size(Samples))
    end, [1, 3, 8]).

%% A dark module is painted in the foreground and a light one in the
%% background, every pixel of the block of a module the same.
the_modules_keep_their_colors(_Config) ->
    Scale = 5,
    Symbol = symbol(),
    #{width := Width, height := Height, bitmap := _, info := _} = Symbol,
    {ImageWidth, _ImageHeight, Samples} = paint(#{scale => Scale}),
    lists:foreach(fun(Y) ->
        lists:foreach(fun(X) ->
            Dark = module_at(Symbol, X, Y) =:= 1,
            Expected = case Dark of true -> {0, 0, 0}; false -> {255, 255, 255} end,
            Pixels = [pixel(Samples, ImageWidth, X * Scale + I, Y * Scale + J)
                      || I <- lists:seq(0, Scale - 1), J <- lists:seq(0, Scale - 1)],
            ?assertEqual([Expected || _ <- Pixels], Pixels)
        end, lists:seq(0, Width - 1))
    end, lists:seq(0, Height - 1)).

%% The colors are the ones the caller named, and they reach both the modules
%% and the quiet zone the coder put around the symbol.
the_colors_are_the_ones_named(_Config) ->
    Scale = 4,
    Symbol = symbol(),
    #{width := Width, height := Height, bitmap := _, info := _} = Symbol,
    Foreground = {16, 76, 128},
    Background = {247, 243, 235},
    {ImageWidth, _ImageHeight, Samples} =
        paint(#{scale => Scale, foreground => Foreground, background => Background}),
    %% A dark module is the foreground, a light one the background.
    lists:foreach(fun({X, Y}) ->
        Expected = case module_at(Symbol, X, Y) of
                       1 -> Foreground;
                       0 -> Background
                   end,
        ?assertEqual(Expected, pixel(Samples, ImageWidth, X * Scale, Y * Scale))
    end, [{X, Y} || Y <- lists:seq(0, Height - 1), X <- lists:seq(0, Width - 1)]).

%% However the symbol is scaled and colored, the picture says the modules it
%% was painted from: read back by the luminance a reader measures, it gives
%% the bitmap of the symbol again.
the_decoration_reads_back(_Config) ->
    Symbol = symbol(),
    lists:foreach(fun(Options) ->
        Picture = paint(Options),
        ?assertEqual(maps:get(bitmap, Symbol), modules(Picture, Options))
    end, [#{}, #{scale => 1}, #{scale => 3}, #{scale => 8},
          #{foreground => {16, 76, 128}, background => {247, 243, 235}}]).

%% A setting the decorator does not know, or a value it does not take, is
%% said out loud instead of being passed over.
invalid_option(_Config) ->
    lists:foreach(fun(Options) ->
        ?assertError({invalid_option, _, _}, paint(Options))
    end, [#{scale => 0}, #{scale => 65}, #{shape => circle},
          #{background => {300, 0, 0}}, #{foreground => {16, 76}}]).

%% A symbol is the map the coder answers with; the old tuple shape, or a
%% picture without the map of what the coder settled on, is refused.
invalid_symbol(_Config) ->
    #{width := Width, height := Height, bitmap := Bitmap, info := Info} = symbol(),
    lists:foreach(fun(Bad) ->
        ?assertError({invalid_symbol, _}, pdf417_decor:paint(Bad, #{}))
    end, [{Width, Height, Bitmap, Info},
          #{width => Width, height => Height, bitmap => Bitmap}]).

%%% ===================================================================
%%% The helpers
%%% ===================================================================

%% A symbol with something in it, as `pdf417' answers with it.
-spec symbol() -> pdf417_decor:symbol().
symbol() ->
    [Symbol] = pdf417:encode(<<"Hello, world!">>),
    Symbol.

-spec paint(map()) -> {pos_integer(), pos_integer(), binary()}.
paint(Options) ->
    pdf417_decor:paint(symbol(), Options).

-spec module_at(pdf417_decor:symbol(),
                non_neg_integer(), non_neg_integer()) -> 0 | 1.
module_at(#{width := Width, height := _Height, bitmap := Bitmap, info := _}, X, Y) ->
    <<_:((Y * Width + X)), Bit:1, _/bitstring>> = Bitmap,
    Bit.

%% The color of one pixel of a picture.
-spec pixel(binary(), pos_integer(), non_neg_integer(), non_neg_integer()) ->
        {0..255, 0..255, 0..255}.
pixel(Samples, RowSize, X, Y) ->
    Skip = (Y * RowSize + X) * 3,
    <<_:Skip/binary, R, G, B, _/binary>> = Samples,
    {R, G, B}.

%% The modules a painted picture says, read back by the luminance a reader
%% measures: the middle of every module is measured, and a measurement
%% darker than the middle of the two colors of the symbol is a dark module.
-spec modules({pos_integer(), pos_integer(), binary()}, map()) -> bitstring().
modules({Width, Height, Samples}, Options) ->
    Scale = maps:get(scale, Options, 8),
    << <<(b2i(measure(Samples, Width, Scale, X, Y) < 0.5)):1>>
        || Y <- lists:seq(0, Height div Scale - 1),
           X <- lists:seq(0, Width div Scale - 1) >>.

-spec measure(binary(), pos_integer(), pos_integer(), non_neg_integer(),
              non_neg_integer()) -> float().
measure(Samples, RowSize, Scale, X, Y) ->
    {R, G, B} = pixel(Samples, RowSize, X * Scale + Scale div 2,
                      Y * Scale + Scale div 2),
    (0.2126 * R + 0.7152 * G + 0.0722 * B) / 255.

-spec b2i(boolean()) -> 0 | 1.
b2i(true) -> 1;
b2i(false) -> 0.