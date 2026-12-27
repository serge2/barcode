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
         no_frame_without_a_bearer_zone/1]).

-spec all() -> [atom()].
all() -> [the_bearer_frame,
          the_text_stands_below_the_frame,
          the_bearer_band_can_be_named,
          no_frame_without_a_bearer_zone].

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
%% of the symbol between them.  The vertical bearer bars are already in the
%% row the coder answered with, so the frame is closed at its four corners.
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
%% the horizontal bands.  The vertical ones come from the row of the coder and
%% keep their own thickness, and the digits keep the room between them.
the_bearer_band_can_be_named(_Config) ->
    Scale = 4,
    Thin = 2 * Scale,
    {ImageWidth, Height, Samples} = paint(#{scale => Scale, bar_height => 20,
                                            bearer => 2}),
    Body = 20 * Scale,
    ?assertEqual(2 * Thin + Body, Height),
    ?assertEqual(solid_row(ImageWidth, <<0, 0, 0>>), row(Samples, ImageWidth, 0)),
    ?assertEqual(solid_row(ImageWidth, <<0, 0, 0>>), row(Samples, ImageWidth, Thin - 1)),
    %% the row under the upper band already belongs to the body: its quiet
    %% zone is light, its vertical bearer bar is dark
    ?assertEqual(<<255, 255, 255>>, pixel(Samples, ImageWidth, Thin, 6 * Scale)),
    ?assertEqual(<<0, 0, 0>>, pixel(Samples, ImageWidth, Thin, 0)),
    %% the vertical bars of the row are still five modules wide
    ?assertEqual(<<0, 0, 0>>, pixel(Samples, ImageWidth, Thin + Body - 1, 4 * Scale)),
    ?assertEqual(<<255, 255, 255>>,
                 pixel(Samples, ImageWidth, Thin + Body - 1, 5 * Scale)).

%% A symbol whose map says nothing about a bearer zone gets no frame: the
%% decorator paints the body and nothing else.
no_frame_without_a_bearer_zone(_Config) ->
    Scale = 4,
    Symbol = {10, 1, <<2#1010101010:10>>, #{text => <<"12">>}},
    {ImageWidth, ImageHeight, _} = itf_14_decor:paint(Symbol, #{scale => Scale,
                                                                bar_height => 20}),
    ?assertEqual(10 * Scale, ImageWidth),
    ?assertEqual(20 * Scale, ImageHeight).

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
