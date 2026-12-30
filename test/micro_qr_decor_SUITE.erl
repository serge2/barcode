-module(micro_qr_decor_SUITE).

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
         the_plain_picture_follows_the_modules/1,
         the_decoration_reads_back/1,
         the_single_eye_is_decorated/1,
         the_quiet_zone_stays_light/1,
         the_wide_gap_is_refused/1,
         the_logo_place_is_refused/1,
         the_png_is_an_rgb_image/1,
         the_round_eye_is_refused/1,
         invalid_option/1,
         invalid_symbol/1]).

-spec all() -> [atom()].
all() -> [picture_size,
          the_plain_picture_follows_the_modules,
          the_decoration_reads_back,
          the_single_eye_is_decorated,
          the_quiet_zone_stays_light,
          the_wide_gap_is_refused,
          the_logo_place_is_refused,
          the_png_is_an_rgb_image,
          the_round_eye_is_refused,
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

picture_size(_Config) ->
    lists:foreach(fun(Options) ->
        Scale = maps:get(scale, Options, 8),
        #{width := Modules} = symbol(),
        {Width, Height, Samples} = micro_qr_decor:paint(symbol(), Options),
        ?assertEqual(Modules * Scale, Width),
        ?assertEqual(Modules * Scale, Height),
        ?assertEqual(Width * Height * 3, byte_size(Samples))
    end, [#{}, #{scale => 1}, #{scale => 4}, #{shape => circle},
          #{shape => rounded, gap => 0.2}]).

the_plain_picture_follows_the_modules(_Config) ->
    Options = #{scale => 6, antialias => false},
    ?assertEqual(maps:get(bitmap, symbol()),
                 modules(micro_qr_decor:paint(symbol(), Options), Options)).

the_decoration_reads_back(_Config) ->
    Symbol = symbol(),
    lists:foreach(fun(Options) ->
        ?assertEqual(maps:get(bitmap, Symbol),
                     modules(micro_qr_decor:paint(Symbol, Options), Options))
    end, [#{}, #{scale => 3}, #{scale => 8},
          #{shape => circle}, #{shape => rounded}, #{shape => squircle},
          #{shape => circle, gap => 0.2}, #{shape => rounded, gap => 0.15}]).

the_single_eye_is_decorated(_Config) ->
    Scale = 9,
    {X, Y} = dark_module(symbol()),
    %% The one finder pattern of the symbology stands in the upper left
    %% corner (6.3.3.2), so the corner of the picture is the only place
    %% where a decorated eye may appear.
    ?assertEqual({0, 0, 0}, pixel_of(#{scale => Scale, antialias => false}, Scale, X, Y)),
    %% The corner of the finder keeps its color under a rounded eye too: the
    %% ring of the finder is what a reader measures to find the symbol, and a
    %% Micro QR symbol is found by its single finder alone.
    ?assertEqual({0, 0, 0},
                 pixel_of(#{scale => Scale, antialias => false, eye => rounded},
                          Scale, X, Y)),
    ?assertEqual({0, 0, 0},
                 pixel_of(#{scale => Scale, antialias => false, eye => rounded},
                          Scale, X + 3, Y)),
    %% The other two corners hold no finder pattern, so their outer module
    %% stays an ordinary module however the eyes are drawn.
    %% The other two corners of a Micro QR symbol hold no finder pattern,
    %% so the module at the upper right corner keeps the color the plain
    %% symbol gives it however the eyes are drawn.
    #{width := Width, bitmap := Bitmap} = symbol(),
    Corner = module_of(Bitmap, Width, Width - 1, 0),
    ?assertEqual(if Corner =:= 1 -> {0, 0, 0}; true -> {255, 255, 255} end,
                 pixel_of(#{scale => Scale, antialias => false, eye => rounded},
                          Scale, Width - 1, 0)).

the_quiet_zone_stays_light(_Config) ->
    Scale = 5,
    #{info := #{quiet_zone := Quiet, modules := Modules}} = symbol(),
    Picture = micro_qr_decor:paint(symbol(), #{scale => Scale, antialias => false}),
    %% The band of two modules the symbology gives is the background, and
    %% the decoration does not touch it.
    lists:foreach(fun(N) ->
        ?assertEqual({255, 255, 255}, pixel(Picture, N * Scale + Scale div 2,
                                                 N * Scale + Scale div 2))
    end, lists:seq(0, Quiet - 1)),
    ?assert(Modules > 0).

the_wide_gap_is_refused(_Config) ->
    %% A fifth of a module between the modules is still read, a quarter is
    %% not — whatever the shape of the modules is.
    ?assertError({invalid_option, gap, _},
                 micro_qr_decor:paint(symbol(), #{gap => 0.25})),
    ?assertError({invalid_option, gap, _},
                 micro_qr_decor:paint(symbol(), #{shape => circle, gap => 0.3})),
    lists:foreach(fun(Gap) ->
        {_Width, _Height, _Samples} = micro_qr_decor:paint(symbol(), #{gap => Gap}),
        ok
    end, [0.0, 0.1, 0.2]).

the_logo_place_is_refused(_Config) ->
    %% A hole in the middle of a symbol this small is not read, whatever
    %% the recovery coding of the level promises about it.
    lists:foreach(fun(Modules) ->
        ?assertError({invalid_option, logo_modules, _},
                     micro_qr_decor:paint(symbol(), #{logo_modules => Modules}))
    end, [1, 2, 3, 4, {3, 3}]).

the_png_is_an_rgb_image(_Config) ->
    {Width, Height, Samples} = micro_qr_decor:paint(symbol(), #{scale => 6}),
    ?assertEqual(Width * Height * 3, byte_size(Samples)),
    ?assert(is_binary(png:rgb_to_png(Width, Height, Samples))).

the_round_eye_is_refused(_Config) ->
    %% A round eye cuts the outer rows of the finder pattern short, and a
    %% reader that looks for the ratio of their runs stops seeing the
    %% symbol.  The rounded eye, which takes less than a module off those
    %% rows, is kept.
    ?assertError({invalid_option, eye, circle},
                 micro_qr_decor:paint(symbol(), #{eye => circle})),
    ?assertError({invalid_option, eye, circle},
                 micro_qr_decor:paint(symbol(), #{eye => circle, shape => rounded})),
    lists:foreach(fun(Options) ->
        Scale = maps:get(scale, Options, 8),
        {Width, Height, _Samples} = micro_qr_decor:paint(symbol(), Options),
        ?assertEqual({17 * Scale, 17 * Scale}, {Width, Height})
    end, [#{eye => square}, #{eye => rounded},
          #{eye => rounded, shape => rounded, gap => 0.2}]).

invalid_option(_Config) ->
    lists:foreach(fun(Options) ->
        ?assertError({invalid_option, _, _}, micro_qr_decor:paint(symbol(), Options))
    end, [#{shape => hexagon}, #{scale => 0}, #{gap => 0.7},
          #{background => {300, 0, 0}}, #{foreground => {16, 76}}]),
    ?assertError({invalid_options, _}, micro_qr_decor:paint(symbol(), [#{scale => 4}])).

invalid_symbol(_Config) ->
    #{width := Width, height := Height, bitmap := Bitmap, info := Info} = symbol(),
    lists:foreach(fun(Bad) ->
        ?assertError({invalid_symbol, _}, micro_qr_decor:paint(Bad, #{}))
    end, [{Width, Height, Bitmap, Info},
          #{width => Width, height => Height, bitmap => Bitmap}]).

%%% ===================================================================
%%% The helpers
%%% ===================================================================

symbol() ->
    micro_qr:encode(<<"01234567">>, #{ecc_level => l}).

%% The modules of a picture, read back through the middle of every module:
%% a module is dark when its middle is closer to the foreground than to the
%% background.
modules({Width, Height, Samples}, Options) ->
    Scale = maps:get(scale, Options, 8),
    << <<(b2i(measure(Samples, Width, Scale, X, Y) < 0.5)):1>>
        || Y <- lists:seq(0, Height div Scale - 1),
           X <- lists:seq(0, Width div Scale - 1)>>.

b2i(true) -> 1;
b2i(false) -> 0.

measure(Samples, Width, Scale, X, Y) ->
    {R, G, B} = pixel(Samples, Width, X * Scale + Scale div 2,
                                Y * Scale + Scale div 2),
    (0.2126 * R + 0.7152 * G + 0.0722 * B) / 255.

%% The color of a pixel of the picture, counted from its upper left corner.
pixel({RowSize, _Height, Samples}, X, Y) ->
    pixel(Samples, RowSize, X, Y).

pixel(Samples, RowSize, X, Y) ->
    Skip = (Y * RowSize + X) * 3,
    <<_:Skip/binary, R, G, B, _/binary>> = Samples,
    {R, G, B}.

%% The color of the middle of a module of the symbol, painted with Options.
pixel_of(Options, Scale, ModuleX, ModuleY) ->
    {RowSize, _Height, Samples} = micro_qr_decor:paint(symbol(), Options),
    pixel(Samples, RowSize, ModuleX * Scale + Scale div 2,
                    ModuleY * Scale + Scale div 2).

%% The first dark module of the symbol, in modules from its upper left
%% corner: the finder pattern of the symbology begins there.
module_of(Bitmap, Width, X, Y) ->
    lists:nth(Y * Width + X + 1, [B || <<B:1>> <= Bitmap]).

dark_module(#{width := Width, bitmap := Bitmap}) ->
    Bits = [B || <<B:1>> <= Bitmap],
    Index = length(lists:takewhile(fun(B) -> B =:= 0 end, Bits)),
    {Index rem Width, Index div Width}.
