-module(qr_decor_SUITE).

%% The contract of the decorator: the shape of the picture it answers with,
%% and the way that picture follows the modules it is painted from.  The
%% pixels are checked through the grid they stand for, not through a
%% reference image: the decoration is a matter of taste, the fidelity to the
%% symbology is not.

-include_lib("stdlib/include/assert.hrl").

-export([all/0, suite/0,
         init_per_suite/1, end_per_suite/1,
         init_per_testcase/2, end_per_testcase/2]).

-export([picture_size/1,
         plain_picture_follows_the_modules/1,
         the_gap_eats_the_module/1,
         the_rounded_modules_are_tracks/1,
         the_shapes_are_not_the_same/1,
         the_eyes_are_found/1,
         the_logo_cuts_a_margin/1,
         the_png_is_an_rgb_image/1,
         the_eyes_keep_their_own_shape/1,
         the_logo_stands_on_the_module_grid/1,
         the_logo_leaves_an_empty_place/1,
         the_logo_box_is_the_one_named/1,
         the_decoration_reads_back/1,
         invalid_option/1,
         invalid_symbol/1]).

-spec all() -> [atom()].
all() -> [picture_size,
          plain_picture_follows_the_modules,
          the_gap_eats_the_module,
          the_rounded_modules_are_tracks,
          the_shapes_are_not_the_same,
          the_eyes_are_found,
          the_logo_cuts_a_margin,
          the_png_is_an_rgb_image,
          the_eyes_keep_their_own_shape,
          the_logo_stands_on_the_module_grid,
          the_logo_leaves_an_empty_place,
          the_logo_box_is_the_one_named,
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

%%%===================================================================
%%% The test cases
%%%===================================================================

%% The picture is the grid of the symbol, scaled: every module becomes a
%% square of `scale' by `scale' pixels.
picture_size(_Config) ->
    Symbol = symbol(),
    #{width := MWidth, height := MHeight, bitmap := _, info := _} = Symbol,
    {Width, Height, Samples} = qr_decor:paint(Symbol, #{scale => 6}),
    ?assertEqual({MWidth * 6, MHeight * 6}, {Width, Height}),
    ?assertEqual(Width * Height * 3, byte_size(Samples)).

%% Painted with hard edges and no settings, the picture says the modules
%% out loud: the square of pixels of a module is one color, the color of
%% the module — the dark one for a dark module, the light one for a light.
plain_picture_follows_the_modules(_Config) ->
    Scale = 5,
    {Width, Height, Samples} = qr_decor:paint(symbol(),
                                              #{scale => Scale, antialias => false}),
    lists:foreach(fun(Y) ->
        lists:foreach(fun(X) ->
            Dark = module_at(symbol(), X, Y) =:= 1,
            Expected = case Dark of true -> {0, 0, 0}; false -> {255, 255, 255} end,
            Pixels = [pixel(Samples, Width, X * Scale + I, Y * Scale + J)
                      || I <- lists:seq(0, Scale - 1), J <- lists:seq(0, Scale - 1)],
            ?assertEqual([Expected || _ <- Pixels], Pixels)
        end, lists:seq(0, Width div Scale - 1))
    end, lists:seq(0, Height div Scale - 1)).

%% The four shapes are four different figures: the corner of a module is
%% its own color only for a square, and is the background for the three
%% shapes that cut it.  The depth of the cut goes from the squircle, which
%% barely touches the corner, to the disc, which cuts the most.
the_shapes_are_not_the_same(_Config) ->
    Scale = 9,
    {X, Y} = plain_dark_module(symbol()),
    Corner = fun(Options) ->
        pixel_of(maps:merge(#{scale => Scale, antialias => false}, Options),
                 Scale, X, Y)
    end,
    ?assertEqual({0, 0, 0}, Corner(#{shape => square})),
    lists:foreach(fun(Shape) ->
        ?assertEqual({255, 255, 255}, Corner(#{shape => Shape}))
    end, [rounded, squircle, circle]),
    %% the area a shape keeps, from the whole module down to the disc: the
%% squircle cuts its corners by 0.4 of a module, the disc by half of it, and
%% the tracks of `rounded' keep the module whole where a run goes straight
%% and give a little at its ends and at its bends.  The count is taken of
%% hard edges, where a pixel belongs to one color or the other.
    Area = fun(Shape) ->
        {_W, _H, Samples} = paint(#{scale => Scale, shape => Shape, antialias => false}),
        dark_pixels(Samples, 0)
    end,
    ?assert(Area(squircle) < Area(square)),
    ?assert(Area(circle) < Area(squircle)),
    ?assert(Area(squircle) < Area(rounded)),
    ?assert(Area(rounded) < Area(square)),
    %% A gap eats the sides of a module from both hands.  The cut of the
    %% squircle follows, but stays short of the half of what is left, so
    %% that the shape keeps its straight sides and is not the disc.
    Wide = 20,
    ?assert(paint(#{scale => Wide, shape => squircle, gap => 0.2,
                    antialias => false}) =/=
            paint(#{scale => Wide, shape => circle, gap => 0.2,
                    antialias => false})).

%% A gap leaves the background between the modules: the middle of a dark
%% module stays dark, its corner, which the module no longer covers, does
%% not.  The same corner is dark without the gap.
the_gap_eats_the_module(_Config) ->
    Scale = 9,
    {X, Y} = plain_dark_module(symbol()),
    Corner = pixel_of(#{scale => Scale, antialias => false}, Scale, X, Y),
    Gapped = pixel_of(#{scale => Scale, antialias => false, gap => 0.3}, Scale, X, Y),
    ?assertEqual({0, 0, 0}, Corner),
    ?assertEqual({255, 255, 255}, Gapped).

%% The eyes of the symbol are drawn as rings: the corner of the box of a
%% finder pattern, which the ring rounds away, is left to the background,
%% while the middle of its top edge stays dark.
the_eyes_are_found(_Config) ->
    Scale = 9,
    #{width := MWidth, height := _, bitmap := _, info := _} = symbol(),
    %% The top-left finder pattern sits at the first dark module of the
    %% symbol, one quiet zone in from the edge of the picture.
    {X, Y} = dark_module(symbol()),
    ?assertEqual({0, 0, 0},
                 pixel_of(#{scale => Scale, antialias => false}, Scale, X, Y)),
    %% The corner module of the finder keeps its color: a reader weighs the
    %% module by its middle, and the ring of the finder is what it measures
    %% to find the symbol.  Only the corner of the pixel grid is rounded off.
    ?assertEqual({0, 0, 0},
                 pixel_center_of(#{scale => Scale, antialias => false,
                                   eye => rounded}, Scale, X, Y)),
    ?assertEqual({255, 255, 255},
                 pixel_of(#{scale => Scale, antialias => false,
                            eye => rounded}, Scale, X, Y)),
    %% The middle of the top edge of the same eye stays dark: the ring is
    %% there, only its corner is rounded away.
    ?assertEqual({0, 0, 0},
                 pixel_of(#{scale => Scale, antialias => false,
                            eye => rounded}, Scale, X + 3, Y)),
    ?assert(MWidth > 0).

%% The eyes know nothing of the settings of a module, and the modules know
%% nothing of the eyes: a gap that eats a module leaves the ring of an eye
%% whole, and discs around an eye do not break it.
the_eyes_keep_their_own_shape(_Config) ->
    Scale = 9,
    {X, Y} = dark_module(symbol()),
    Options = #{scale => Scale, antialias => false, shape => circle, gap => 0.4},
    %% The middle of the ring of the eye, the point a module drawn as a
    %% small disc with a wide gap would leave white.
    ?assertEqual({0, 0, 0}, pixel_of(Options, Scale, X + 3, Y)),
    ?assertEqual({0, 0, 0}, pixel_of(Options, Scale, X, Y + 3)),
    %% And the same settings leave a plain module to the background.
    {PX, PY} = plain_dark_module(symbol()),
    ?assertEqual({255, 255, 255}, pixel_of(Options, Scale, PX, PY)).

%% The box of a logo stands on the grid of the symbol: the modules it
%% covers are switched off whole, and the edge of the image falls on the
%% line between two modules, never into the middle of one.
the_logo_stands_on_the_module_grid(_Config) ->
    Scale = 8,
    #{width := Width, height := Height, bitmap := _, info := _} = symbol(),
    Options = #{scale => Scale, antialias => false, logo_modules => 7},
    {Row, _Height, Samples} = qr_decor:paint(symbol(), Options),
    %% The box of seven modules sits in the middle of the odd side, the
    %% image of five of them inside the margin of one.
    Corner = (Width - 7) div 2,
    Image = Corner + 1,
    Last = Image + 5,
    Edge = Image * Scale,
    ?assertEqual(pixel(Samples, Row, Edge, Edge), pixel(Samples, Row, Edge + Scale - 1, Edge)),
    %% The module just outside the box is left to the symbol: the plain
    %% picture says the same there.
    {Row, _, Plain} = qr_decor:paint(symbol(), #{scale => Scale, antialias => false}),
    ?assertEqual(pixel(Plain, Row, (Corner - 1) * Scale, Edge),
                 pixel(Samples, Row, (Corner - 1) * Scale, Edge)),
    %% And the margin of one module is background through all its width.
    ?assertEqual([{255, 255, 255} || _ <- lists:seq(0, Scale - 1)],
                 [pixel(Samples, Row, Corner * Scale + I, Corner * Scale + 1)
                  || I <- lists:seq(0, Scale - 1)]),
    ?assert(Height > 0).

%% A logo named by its size alone leaves the place empty: the modules of
%% the box are switched off, nothing is painted over them, and the place
%% stays the background of the symbol.
the_logo_leaves_an_empty_place(_Config) ->
    Scale = 8,
    #{width := Width, height := _, bitmap := _, info := _} = symbol(),
    Options = #{scale => Scale, antialias => false, logo_modules => 7},
    {Row, _, Samples} = qr_decor:paint(symbol(), Options),
    %% The box of seven modules sits in the middle of the odd side, and
    %% every pixel of it is the background.
    Corner = (Width - 7) div 2,
    ?assertEqual([{255, 255, 255} || _ <- lists:seq(0, 48)],
                 [pixel(Samples, Row, Corner * Scale + I div 7, Corner * Scale + I rem 7)
                  || I <- lists:seq(0, 48)]),
    %% And the modules just outside the box belong to the symbol: the same
    %% pixels of the plain picture are not all background.
    {Row, _, Plain} = qr_decor:paint(symbol(), #{scale => Scale, antialias => false}),
    ?assert(lists:any(fun(P) -> P =:= {0, 0, 0} end,
                      [pixel(Plain, Row, (Corner - 1) * Scale, Y)
                       || Y <- lists:seq(Corner * Scale, (Corner + 7) * Scale - 1)])).

%% The box of a logo is the one the caller named, and only that: the
%% painter neither grows it nor shrinks it, and asks for the size when it
%% was not given.  How much of the symbol the logo may take is a decision
%% about the message — the coder reports `recovery', what the error
%% correction of the version and level brings back, and the caller weighs
%% the box against that number.
the_logo_box_is_the_one_named(_Config) ->
    Scale = 8,
    [Symbol] = qrcode:encode(<<"x">>, #{version => 1, ecc_level => l}),
    #{recovery := Recovery} = maps:get(info, Symbol),
    %% Level L of version 1 restores three codewords of eight modules.
    ?assertEqual(24, Recovery),
    %% A box named plainly is painted plainly, whatever the recovery says.
    {Row, _, Samples} = qr_decor:paint(Symbol, #{scale => Scale, antialias => false,
                                                 logo_modules => 9}),
    ?assertEqual([{255, 255, 255} || _ <- lists:seq(0, 8)],
                 [pixel(Samples, Row, 10 * Scale + I, 10 * Scale)
                  || I <- lists:seq(0, 8)]),
    %% Without the setting there is no place at all: the symbol is painted
    %% whole.
    {Row, _, Whole} = qr_decor:paint(Symbol, #{scale => Scale, antialias => false}),
    ?assertEqual([{0, 0, 0}, {255, 255, 255}],
                 lists:usort([pixel(Whole, Row, X, 10 * Scale)
                              || X <- lists:seq(10 * Scale, 12 * Scale)])).

%% The place left for a logo covers modules of the symbol: the same pixels
%% of the plain picture, painted without the place, are not all background.
the_logo_cuts_a_margin(_Config) ->
    Scale = 8,
    Options = #{scale => Scale, antialias => false, logo_modules => 4},
    {Row, _, Samples} = qr_decor:paint(symbol(), Options),
    CenterX = Row div 2,
    CenterY = Row div 2,
    ?assertEqual([{255, 255, 255} || _ <- lists:seq(0, 3)],
                 [pixel(Samples, Row, CenterX - Scale + I, CenterY)
                  || I <- lists:seq(0, 3)]),
    {Row, _, Plain} = qr_decor:paint(symbol(), #{scale => Scale, antialias => false}),
    ?assert(lists:any(fun(X) -> pixel(Plain, Row, X, CenterY) =:= {0, 0, 0} end,
                      lists:seq(CenterX - Scale, CenterX + 2 * Scale))).

%% The file the decorator writes is a PNG of three 8-bit samples: what the
%% reader sees is a color image, not a bitmap of modules.
the_png_is_an_rgb_image(_Config) ->
    {Width, Height, Samples} = qr_decor:paint(symbol(), #{scale => 4}),
    Png = png:rgb_to_png(Width, Height, Samples),
    ?assertEqual(<<137, 80, 78, 71, 13, 10, 26, 10>>, binary:part(Png, 0, 8)),
    ?assertEqual(<<"IHDR">>, binary:part(Png, 12, 4)),
    <<W:32, H:32, Depth:8, ColorType:8, _/binary>> = binary:part(Png, 16, 10),
    ?assertEqual({Width, Height}, {W, H}),
    ?assertEqual({8, 2}, {Depth, ColorType}).

%% However a module is drawn, the middle of it keeps its own color, and
%% read back by the luminance a reader measures the picture gives the
%% bitmap of the symbol again.  Only the modules are checked here: an eye
%% drawn round leaves the corners of its box, which is what the eye tests
%% of their own say, and a place left for a logo switches its modules off
%% on purpose.
the_decoration_reads_back(_Config) ->
    Symbol = symbol(),
    lists:foreach(fun(Options) ->
        Picture = qr_decor:paint(Symbol, Options),
        ?assertEqual(maps:get(bitmap, Symbol), modules(Picture, Options))
    end, [#{}, #{scale => 1}, #{scale => 3}, #{scale => 8},
          #{shape => circle}, #{shape => rounded},
          #{shape => squircle}, #{shape => circle, gap => 0.2},
          #{shape => rounded, gap => 0.15}]).



%% A setting the decorator does not know, or a value it does not take, is
%% said out loud instead of being passed over.
invalid_option(_Config) ->
    lists:foreach(fun(Options) ->
        ?assertError({invalid_option, _, _}, qr_decor:paint(symbol(), Options))
    end, [#{shape => hexagon}, #{scale => 0}, #{gap => 0.7}, #{eyes => rounded},
          #{radius => 0.3}, #{eye_overlap => 0.5}, #{eye_radius => 2.5},
          #{background => {300, 0, 0}}, #{foreground => {16, 76}}]).

%% A symbol is the map the coder answers with; the old tuple shape, or a
%% picture without the map of what the coder settled on, is refused.
invalid_symbol(_Config) ->
    #{width := Width, height := Height, bitmap := Bitmap, info := Info} = symbol(),
    lists:foreach(fun(Bad) ->
        ?assertError({invalid_symbol, _}, qr_decor:paint(Bad, #{}))
    end, [{Width, Height, Bitmap, Info},
          #{width => Width, height => Height, bitmap => Bitmap}]).

%% The tracks of `rounded' are drawn over the row of modules, not over each
%% module of it: the end of a run is rounded away, the seam of two modules of
%% one run stays whole, and the place where a run turns around a light module
%% is filled.  The elbow below is three dark modules; the grid is drawn by
%% hand so that the three cases stand where they can be named.
the_rounded_modules_are_tracks(_Config) ->
    Scale = 8,
    Grid = <<0:5, 2#01100:5, 2#01000:5, 0:5>>,
    Picture = qr_decor:paint(#{width => 5, height => 4, bitmap => Grid, info => #{}},
                             #{scale => Scale, shape => rounded,
                                             antialias => false}),
    {RowSize, _, Samples} = Picture,
    At = fun(X, Y) -> pixel(Samples, RowSize, X, Y) end,
    Dark = {0, 0, 0}, Light = {255, 255, 255},
    %% the corner of the module at the end of the run, cut away
    ?assertEqual(Light, At(2 * Scale + Scale - 1, Scale - 1)),
    %% the seam of the two modules of the run, whole
    ?assertEqual(Dark, At(2 * Scale, Scale + Scale div 2)),
    %% the bend of the run, rounded inward: the point of the corner stays
    %% dark, the middle of the light module behind it does not
    ?assertEqual(Dark, At(2 * Scale, 2 * Scale)),
    ?assertEqual(Light, At(2 * Scale + Scale div 2, 2 * Scale + Scale div 2)),
    %% the gap does not reach the tracks: the same three places of the same
    %% picture, asked with a gap
    {RowSize2, _, Samples2} = qr_decor:paint(#{width => 5, height => 4, bitmap => Grid, info => #{}},
                             #{scale => Scale,
                                                             shape => rounded,
                                                             gap => 0.3,
                                                             antialias => false}),
    At2 = fun(X, Y) -> pixel(Samples2, RowSize2, X, Y) end,
    ?assertEqual(Dark, At2(2 * Scale, Scale + Scale div 2)),
    ?assertEqual(Dark, At2(2 * Scale, 2 * Scale)).

%%%===================================================================
%%% The helpers
%%%===================================================================

%% A symbol with something in it: the quiet zone, the eyes and the data
%% around the middle, which is what the decorator has to live with.
-spec symbol() -> qr_decor:symbol().
symbol() ->
    [Symbol] = qrcode:encode(<<"https://example.com/demo">>, #{ecc_level => h}),
    Symbol.

-spec paint(map()) -> {pos_integer(), pos_integer(), binary()}.
paint(Options) ->
    qr_decor:paint(symbol(), Options).

%% The color of the pixel of a picture painted with these settings.  The
%% module names the module of the symbol, the pixel the corner of that
%% module.
-spec pixel_of(map(), pos_integer(), non_neg_integer(), non_neg_integer()) ->
        {0..255, 0..255, 0..255}.
pixel_of(Options, Scale, ModuleX, ModuleY) ->
    {RowSize, _Height, Samples} = paint(Options),
    pixel(Samples, RowSize, ModuleX * Scale, ModuleY * Scale).

%% The color at the middle of a module: what a reader measures when it
%% decides whether the module is dark.
-spec pixel_center_of(map(), pos_integer(), non_neg_integer(), non_neg_integer()) ->
        {0..255, 0..255, 0..255}.
pixel_center_of(Options, Scale, ModuleX, ModuleY) ->
    {RowSize, _Height, Samples} = paint(Options),
    pixel(Samples, RowSize, ModuleX * Scale + Scale div 2,
                    ModuleY * Scale + Scale div 2).

-spec module_at(qr_decor:symbol(), non_neg_integer(), non_neg_integer()) ->
        0 | 1.
module_at(#{width := Width, height := _Height, bitmap := Bitmap, info := _Info}, X, Y) ->
    <<_:((Y * Width + X)), Bit:1, _/bitstring>> = Bitmap,
    Bit.

%% The first dark module of the symbol, scanning from its top left corner.
-spec dark_module(qr_decor:symbol()) -> {non_neg_integer(), non_neg_integer()}.
dark_module(#{width := Width, height := Height, bitmap := _, info := _} = Symbol) ->
    hd([{X, Y} || Y <- lists:seq(0, Height - 1), X <- lists:seq(0, Width - 1),
                  module_at(Symbol, X, Y) =:= 1]).

%% The first dark module that is not part of a finder pattern: the eyes are
%% drawn by their own settings and know nothing of the gap of a module.
-spec plain_dark_module(qr_decor:symbol()) -> {non_neg_integer(), non_neg_integer()}.
plain_dark_module(#{width := Width, height := Height, bitmap := _, info := _} = Symbol) ->
    hd([{X, Y} || Y <- lists:seq(0, Height - 1), X <- lists:seq(0, Width - 1),
                  module_at(Symbol, X, Y) =:= 1,
                  not in_a_finder({X, Y}, Symbol)]).

-spec in_a_finder({non_neg_integer(), non_neg_integer()}, qr_decor:symbol()) -> boolean().
in_a_finder({X, Y}, Symbol) ->
    {MinX, MinY, MaxX, MaxY} = dark_box(Symbol),
    lists:any(fun({BX, BY}) -> X >= BX andalso X =< BX + 6 andalso
                              Y >= BY andalso Y =< BY + 6 end,
              [{MinX, MinY}, {MaxX - 6, MinY}, {MinX, MaxY - 6}]).

%% The box of the dark modules of the symbol, the quiet zone left out.
-spec dark_box(qr_decor:symbol()) ->
        {non_neg_integer(), non_neg_integer(), non_neg_integer(), non_neg_integer()}.
dark_box(#{width := Width, height := Height, bitmap := _, info := _} = Symbol) ->
    Places = [{X, Y} || Y <- lists:seq(0, Height - 1), X <- lists:seq(0, Width - 1),
                        module_at(Symbol, X, Y) =:= 1],
    {lists:min([X || {X, _} <- Places]), lists:min([Y || {_, Y} <- Places]),
     lists:max([X || {X, _} <- Places]), lists:max([Y || {_, Y} <- Places])}.

%% The number of the dark pixels of a picture.
-spec dark_pixels(binary(), non_neg_integer()) -> non_neg_integer().
dark_pixels(<<R, _, B, Rest/binary>>, Acc) when R < 128, B < 128 ->
    dark_pixels(Rest, Acc + 1);
dark_pixels(<<_, _, _, Rest/binary>>, Acc) ->
    dark_pixels(Rest, Acc);
dark_pixels(<<>>, Acc) ->
    Acc.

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
%% This is the check that a decoration does not destroy what it decorates;
%% it belongs to the test, not to the interface of the decorator.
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
