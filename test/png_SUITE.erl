-module(png_SUITE).

%% The writer of the PNG format: the header it paints and the pairs of color
%% type and bit depth it accepts.

-include_lib("common_test/include/ct.hrl").
-include_lib("stdlib/include/assert.hrl").

-export([all/0,
         init_per_testcase/2,
         end_per_testcase/2,
         default_is_a_bitmap/1,
         color_types/1,
         rejected_pairs/1,
         saves_a_file/1]).

-spec all() -> [atom()].
all() -> [default_is_a_bitmap, color_types, rejected_pairs, saves_a_file].

-spec init_per_testcase(atom(), list()) -> list().
init_per_testcase(_Case, Config) -> Config.

-spec end_per_testcase(atom(), list()) -> ok.
end_per_testcase(_Case, _Config) -> ok.

%% The bitmap of two rows of four modules, half of them dark.
-spec bitmap() -> bitstring().
bitmap() -> <<0:1,1:1,1:1,0:1, 1:1,0:1,0:1,1:1>>.

%% The body of the IHDR chunk: after the signature, the length and the name.
-spec ihdr(binary()) -> binary().
ihdr(Png) ->
    ?assertEqual(<<0,0,0,13>>, binary:part(Png, 8, 4)),
    ?assertEqual(<<"IHDR">>, binary:part(Png, 12, 4)),
    binary:part(Png, 16, 13).

-spec default_is_a_bitmap(list()) -> ok.
default_is_a_bitmap(_Config) ->
    Png = png:bitmap_to_png(4, 2, bitmap(), grayscale, 1),
    ?assertEqual(<<137,80,78,71,13,10,26,10>>, binary:part(Png, 0, 8)),
    ?assertMatch(<<4:32, 2:32, 1:8, 0:8, 0:8, 0:8, 0:8>>, ihdr(Png)).

-spec color_types(list()) -> ok.
color_types(_Config) ->
    lists:foreach(
      fun({ColorType, BitDepth, DepthValue, ColorValue}) ->
              ?assertMatch(<<4:32, 2:32, DepthValue:8, ColorValue:8, 0:8, 0:8, 0:8>>,
                           ihdr(png:bitmap_to_png(4, 2, bitmap(), ColorType, BitDepth)))
      end,
      [{grayscale, 1, 1, 0}, {grayscale, 8, 8, 0}, {grayscale, 16, 16, 0},
       {rgb, 8, 8, 2}, {rgb, 16, 16, 2}]).

-spec saves_a_file(list()) -> ok.
saves_a_file(Config) ->
    Filename = filename:join(?config(priv_dir, Config), "saved.png"),
    ok = png:save(Filename, 4, 2, bitmap(), rgb, 8),
    ?assertEqual(png:bitmap_to_png(4, 2, bitmap(), rgb, 8),
                 element(2, file:read_file(Filename))).

-spec rejected_pairs(list()) -> ok.
rejected_pairs(_Config) ->
    lists:foreach(
      fun({ColorType, BitDepth}) ->
              ?assertException(error, {png, {invalid_color_type, ColorType, BitDepth}},
                               png:bitmap_to_png(4, 2, bitmap(), ColorType, BitDepth))
      end,
      [{rgb, 1}, {rgb, 2}, {rgb, 4}, {grayscale, 3}]).
