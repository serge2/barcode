-module(png_SUITE).

%% The PNG format: the writer's header and the pairs of color type and bit
%% depth it accepts, and the reader's way back to the pixels.

-include_lib("common_test/include/ct.hrl").
-include_lib("stdlib/include/assert.hrl").

-export([all/0,
         init_per_testcase/2,
         end_per_testcase/2,
         default_is_a_bitmap/1,
         color_types/1,
         rejected_pairs/1,
         saves_a_file/1,
         reads_back_grayscale/1,
         reads_back_rgb/1,
         rejects_non_png/1,
         rejects_unsupported_depth/1]).

-spec all() -> [atom()].
all() -> [default_is_a_bitmap, color_types, rejected_pairs, saves_a_file,
          reads_back_grayscale, reads_back_rgb, rejects_non_png,
          rejects_unsupported_depth].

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

%% The reader gives back the 8-bit grayscale pixels the writer painted: the
%% bitmap inverted, each bit scaled to a full byte of coverage.
-spec reads_back_grayscale(list()) -> ok.
reads_back_grayscale(Config) ->
    Filename = filename:join(?config(priv_dir, Config), "gray.png"),
    ok = png:save(Filename, 4, 2, bitmap(), grayscale, 8),
    ?assertEqual({4, 2, grayscale, 8, <<255,0,0,255, 0,255,255,0>>},
                 png:load(Filename)).

%% The reader gives back the 8-bit rgb samples exactly as they were written.
-spec reads_back_rgb(list()) -> ok.
reads_back_rgb(Config) ->
    Samples = <<10,20,30, 40,50,60, 70,80,90, 100,110,120,
                130,140,150, 160,170,180, 190,200,210, 220,230,240>>,
    Filename = filename:join(?config(priv_dir, Config), "rgb.png"),
    ok = png:save_rgb(Filename, 4, 2, Samples),
    ?assertEqual({4, 2, rgb, 8, Samples}, png:load(Filename)).

-spec rejects_non_png(list()) -> ok.
rejects_non_png(Config) ->
    Content = <<"this is not a png">>,
    Filename = filename:join(?config(priv_dir, Config), "garbage.bin"),
    ok = file:write_file(Filename, Content),
    ?assertException(error, {png, {not_a_png, Content}}, png:load(Filename)).

%% The reader takes the 8-bit, non-interlaced forms only; a 1-bit PNG is a
%% well-formed PNG, but not one the reader handles.
-spec rejects_unsupported_depth(list()) -> ok.
rejects_unsupported_depth(Config) ->
    Filename = filename:join(?config(priv_dir, Config), "one_bit.png"),
    ok = png:save(Filename, 4, 2, bitmap(), grayscale, 1),
    ?assertException(error, {png, {unsupported_format, {1, 0, 0}}},
                     png:load(Filename)).
