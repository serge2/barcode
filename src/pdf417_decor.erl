-module(pdf417_decor).

%% The decorator of a PDF417 symbol: it takes the picture `pdf417' answers
%% with and paints it again, larger and in the colors a caller asks for.
%% The symbology is not touched — every module keeps its place and its
%% meaning, and a reader that reads the plain symbol reads this one too.
%% What comes out is a picture of the symbol, three 8-bit samples per
%% pixel, which `png:rgb_to_png/3' writes into a file.
%%
%% The decoration is deliberately plain: a module is a solid square of the
%% foreground, the background is everything else, and the whole symbol is
%% scaled by the same factor.  There are no shapes, no gaps and no eyes to
%% draw here — a PDF417 symbol is a stack of rows of bars, and the reader
%% measures the runs of dark and light along a row, so the modules are left
%% exactly as the coder made them.
%%
%% The settings are:
%% the scale                    - pixels per module
%% the background               - the color of a light module and of the
%%                                quiet zone around the symbol
%% the foreground               - the color of a dark module

-export([paint/2]).

-export_type([symbol/0]).

-type color() :: {0..255, 0..255, 0..255}.

%% A symbol as `pdf417' answers with it: the width and the height in modules
%% and the bitmap of them, one bit per module, dark being 1, and the map of
%% what the coder settled on.  The painter works with the bitmap alone, but
%% the map is part of the symbol it is given.
-type symbol() :: #{width => pos_integer(),
                    height => pos_integer(),
                    bitmap => bitstring(),
                    info => map()}.


%% The picture of a symbol as `pdf417' answers with it — the width and the
%% height in modules and the bitmap of them — and the settings below.  The
%% answer is the width and the height of the picture in pixels and its
%% samples: three bytes per pixel, the rows in order.
-spec paint(symbol(), map()) -> {pos_integer(), pos_integer(), binary()}.
paint(#{width := Width, height := Height, bitmap := Bitmap, info := _Info}, Options) ->
    O = parse_options(Options),
    Scale = maps:get(scale, O),
    Foreground = maps:get(foreground, O),
    Background = maps:get(background, O),
    ImageWidth = Width * Scale,
    ImageHeight = Height * Scale,
    Rows = [lists:duplicate(Scale, paint_module_row(Row, Scale, Foreground, Background))
            || Row <- module_rows(Bitmap, Width, Height)],
    {ImageWidth, ImageHeight, iolist_to_binary(Rows)};
paint(Symbol, _Options) ->
    error({invalid_symbol, Symbol}).


%%% ===================================================================
%%% The settings
%%% ===================================================================

%% The settings a call may ask for, with their defaults.
-spec options() -> map().
options() ->
    #{scale => 8,                    % pixels per module
      background => {255, 255, 255},
      foreground => {0, 0, 0}}.

-spec parse_options(map()) -> map().
parse_options(Options) when is_map(Options) ->
    maps:fold(fun check_option/3, options(), Options);
parse_options(Options) ->
    error({invalid_options, Options}).

-spec check_option(atom(), term(), map()) -> map().
check_option(scale, Value, Acc) when is_integer(Value), Value >= 1, Value =< 64 ->
    Acc#{scale => Value};
check_option(background, Value, Acc) ->
    case is_color(Value) of
        true -> Acc#{background => Value};
        false -> error({invalid_option, background, Value})
    end;
check_option(foreground, Value, Acc) ->
    case is_color(Value) of
        true -> Acc#{foreground => Value};
        false -> error({invalid_option, foreground, Value})
    end;
check_option(Name, Value, _Acc) ->
    error({invalid_option, Name, Value}).

-spec is_color(term()) -> boolean().
is_color({R, G, B}) when is_integer(R), R >= 0, R =< 255,
                         is_integer(G), G >= 0, G =< 255,
                         is_integer(B), B >= 0, B =< 255 ->
    true;
is_color(_) ->
    false.


%%% ===================================================================
%%% The painting
%%% ===================================================================

%% The rows of the bitmap, each as the bits of one module row.
-spec module_rows(bitstring(), pos_integer(), pos_integer()) -> [bitstring()].
module_rows(Bitmap, Width, Height) ->
    [begin
         <<_:((Y * Width)), Row:Width/bitstring, _/bitstring>> = Bitmap,
         Row
     end || Y <- lists:seq(0, Height - 1)].

%% One module row of the bitmap as one row of the picture: every module
%% becomes a block of `Scale' pixels of its color.
-spec paint_module_row(bitstring(), pos_integer(), color(), color()) -> iolist().
paint_module_row(Row, Scale, Foreground, Background) ->
    [lists:duplicate(Scale, module_color(Bit, Foreground, Background))
     || <<Bit:1>> <= Row].

-spec module_color(0 | 1, color(), color()) -> binary().
module_color(1, Foreground, _Background) ->
    color_bytes(Foreground);
module_color(0, _Foreground, Background) ->
    color_bytes(Background).

%% The three samples of one color, as they stand.
-spec color_bytes(color()) -> binary().
color_bytes({R, G, B}) ->
    <<R, G, B>>.