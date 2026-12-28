-module(itf_14_decor_SUITE).

%% The painting of an ITF-14 carton symbol: the bearer frame the decorator
%% closes around the body, and the digits of the text written under it.

-include_lib("stdlib/include/assert.hrl").

-export([all/0, suite/0,
         init_per_suite/1, end_per_suite/1,
         init_per_testcase/2, end_per_testcase/2]).

-export([the_bearer_frame/1,
         the_text_stands_below_the_frame/1,
         the_bearer_band_can_be_named/1,
         the_horizontal_bearer_has_no_vertical_bars/1,
         bearer_options_are_refused_elsewhere/1]).

-spec all() -> [atom()].
all() -> [the_bearer_frame,
          the_text_stands_below_the_frame,
          the_bearer_band_can_be_named,
          the_horizontal_bearer_has_no_vertical_bars,
          bearer_options_are_refused_elsewhere].

-spec suite() -> [[]].
suite() -> [].

-spec init_per_suite([tuple()]) -> [tuple()].
init_per_suite(Config) -> Config.

-spec end_per_suite([tuple()]) -> term().
end_per_suite(_Config) -> ok.

-spec init_per_testcase(atom(), [tuple()]) -> [tuple()].
init_per_testcase(_Case, Config) -> Config.

-spec end_per_testcase(atom(), [tuple()]) -> term().
end_per_testcase(_Case, _Config) -> ok.

%%%===================================================================
%%% Test cases
%%%===================================================================

%% Five modules of bearer at the top and the same at the bottom, and the body
%% of the symbol between them.  The decorator closes the frame itself: the
%% vertical bearer bars are added to the row of the coder, so the frame is
%% closed at its four corners.
the_bearer_frame(_Config) ->
    Scale = 4,
    Bearer = 5 * Scale,
    {ImageWidth, ImageHeight, Samples} = paint(#{scale => Scale, bar_height => 20}),
    ?assertEqual(165 * Scale, ImageWidth),
    ?assert(ImageHeight >= 2 * Bearer + 20 * Scale),
    ?assertEqual(solid_row(ImageWidth, <<0, 0, 0>>),
                 row(Samples, ImageWidth, 0)),
    ?assertEqual(solid_row(ImageWidth, <<0, 0, 0>>),
                 row(Samples, ImageWidth, Bearer - 1)),
    %% the first row of the body carries the vertical bearer bars again
    ?assertEqual(<<0, 0, 0>>, binary:part(Samples, Bearer * ImageWidth * 3, 3)),
    ?assertEqual(solid_row(ImageWidth, <<0, 0, 0>>),
                 row(Samples, ImageWidth, ImageHeight - 1)),
    %% the corners of the frame are dark, as the vertical bars of the row say
    ?assertEqual(<<0, 0, 0>>, binary:part(Samples, 0, 3)),
    ?assertEqual(<<0, 0, 0>>,
                 binary:part(Samples, (ImageWidth - 1) * 3, 3)).

%% The digits are written under the lower bearer band, and they stay between
%% the two vertical ones: the frame keeps the body, the text keeps the room
%% inside it.
the_text_stands_below_the_frame(_Config) ->
    Scale = 4,
    Bearer = 5 * Scale,
    {ImageWidth, PlainHeight, _} = paint(#{scale => Scale, bar_height => 20}),
    {_, TextHeight, Samples} = paint(#{scale => Scale, bar_height => 20,
                                       hri => true}),
    ?assert(TextHeight > PlainHeight + Scale),
    Body = PlainHeight - 2 * Bearer,
    %% the frame ends where it ended without the text: the lower band is the
    %% last row of it, solid dark, and the row under it is the light gap
    ?assertEqual(solid_row(ImageWidth, <<0, 0, 0>>),
                 row(Samples, ImageWidth, Bearer + Body + Bearer - 1)),
    ?assertEqual(solid_row(ImageWidth, <<255, 255, 255>>),
                 row(Samples, ImageWidth, Bearer + Body + Bearer)),
    %% the digits come after the gap, and the last row of the picture is one
    %% of them, not the bearer band any more
    ?assert(not is_solid_row(row(Samples, ImageWidth, TextHeight - 1))),
    Ink = [{X, Y} || X <- lists:seq(0, ImageWidth - 1),
                     Y <- lists:seq(Bearer + Body + Bearer + Scale, TextHeight - 1),
                     binary:at(Samples, (Y * ImageWidth + X) * 3) < 128],
    ?assert(Ink =/= []),
    %% no ink of a digit reaches the vertical bearer bars or the quiet zone
    ?assertEqual([], [P || {X, _} = P <- Ink,
                           X < Bearer orelse X >= ImageWidth - Bearer]).

%% GS1 5.3.2.4 knows two kinds of bearer bar, one for a printing plate and a
%% thinner one for a plateless method, so the caller may name the thickness of
%% the bearer bars.  One thickness rules the whole frame: the vertical bars
%% and the horizontal bands are as thick as the setting says, and the digits
%% keep the room between the vertical bars.
the_bearer_band_can_be_named(_Config) ->
    Scale = 4,
    Thin = 2 * Scale,
    {ImageWidth, Height, Samples} = paint(#{scale => Scale, bar_height => 20,
                                            bearer_thickness => 2}),
    Body = 20 * Scale,
    ?assertEqual(2 * Thin + Body, Height),
    ?assertEqual(solid_row(ImageWidth, <<0, 0, 0>>), row(Samples, ImageWidth, 0)),
    ?assertEqual(solid_row(ImageWidth, <<0, 0, 0>>), row(Samples, ImageWidth, Thin - 1)),
    %% the row under the upper band already belongs to the body: the vertical
    %% bearer bar is two modules wide now, and the quiet zone behind it light
    ?assertEqual(<<0, 0, 0>>, pixel(Samples, ImageWidth, Thin, 0)),
    ?assertEqual(<<0, 0, 0>>, pixel(Samples, ImageWidth, Thin, Thin - 1)),
    ?assertEqual(<<255, 255, 255>>, pixel(Samples, ImageWidth, Thin, Thin)),
    %% the last row of the body carries the vertical bars again
    ?assertEqual(<<0, 0, 0>>, pixel(Samples, ImageWidth, Thin + Body - 1, 0)),
    ?assertEqual(<<255, 255, 255>>,
                 pixel(Samples, ImageWidth, Thin + Body - 1, Thin)).

%% The horizontal bearer leaves the vertical bars out: the bands close the
%% body from above and below, and the row keeps its own width.
the_horizontal_bearer_has_no_vertical_bars(_Config) ->
    Scale = 4,
    Bearer = 5 * Scale,
    {ImageWidth, ImageHeight, Samples} = paint(#{scale => Scale, bar_height => 20,
                                                 bearer => horizontal}),
    ?assertEqual(155 * Scale, ImageWidth),
    ?assertEqual(2 * Bearer + 20 * Scale, ImageHeight),
    ?assertEqual(solid_row(ImageWidth, <<0, 0, 0>>), row(Samples, ImageWidth, 0)),
    %% the first row of the body starts with the quiet zone of the row: no
    %% vertical bearer bar darkens its left edge
    ?assertEqual(<<255, 255, 255>>,
                 binary:part(Samples, Bearer * ImageWidth * 3, 3)).

%% The bearer bars belong to the symbology: a decorator of another symbology
%% refuses a bearer setting, whatever the value, since a frame around a symbol
%% which has no bearer bars is a lie on a carton.
bearer_options_are_refused_elsewhere(_Config) ->
    Symbol = std_2_of_5:encode(<<"123456">>),
    ?assertException(error, {invalid_option, bearer, full},
                     std_2_of_5_decor:paint(Symbol, #{bearer => full})),
    ?assertException(error, {invalid_option, bearer, horizontal},
                     std_2_of_5_decor:paint(Symbol, #{bearer => horizontal})),
    ?assertException(error, {invalid_option, bearer_thickness, 3},
                     std_2_of_5_decor:paint(Symbol, #{bearer_thickness => 3})).

%%%===================================================================
%%% The helpers
%%%===================================================================

-spec paint(map()) -> {pos_integer(), pos_integer(), binary()}.
paint(Options) ->
    itf_14_decor:paint(itf_14:encode(<<"00000000000000">>), Options).

-spec row(binary(), pos_integer(), non_neg_integer()) -> binary().
row(Samples, RowSize, Y) ->
    binary:part(Samples, Y * RowSize * 3, RowSize * 3).

-spec solid_row(pos_integer(), binary()) -> binary().
solid_row(ImageWidth, Color) ->
    binary:copy(Color, ImageWidth).

-spec pixel(binary(), pos_integer(), non_neg_integer(), non_neg_integer()) -> binary().
pixel(Samples, RowSize, Y, X) ->
    binary:part(Samples, (Y * RowSize + X) * 3, 3).

-spec is_solid_row(binary()) -> boolean().
is_solid_row(Row) ->
    Same = binary:copy(binary:part(Row, 0, 3), byte_size(Row) div 3),
    binary:longest_common_prefix([Row, Same]) =:= byte_size(Row).
