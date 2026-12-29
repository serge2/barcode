-module(micro_qr_decor).

%% The decorator of a Micro QR symbol: it takes the picture `micro_qr'
%% answers with and paints it again, prettier.  The symbology is not
%% touched — every module keeps its place and its meaning, and a reader
%% that reads the plain symbol reads this one too, as long as the
%% decoration leaves the modules it is made of distinguishable.  What
%% comes out is a picture of the symbol, three 8-bit samples per pixel,
%% which `png:rgb_to_png/3' writes into a file.
%%
%% The decoration is the decoration of a QR Code symbol, and this engine
%% borrows it from `qr_decor': the shape of a module, the gap between the
%% modules, the eyes, the colors.  A Micro QR symbol has a single finder
%% pattern, in the upper left corner (6.3.3.2), and the painter finds the
%% eyes by looking at the corners of the symbol, so it decorates the one
%% eye it recognizes and leaves the rest alone.
%%
%% What the decoration must not do is destroy the symbol.  The quiet zone
%% the coder put around the symbol — two modules of it, half of what a QR
%% Code symbol gives (6.3.8) — stays the color of the background.  Two
%% settings of `qr_decor' are not offered here, the round eye and the
%% place left for a logo: a symbol of 11 to 17 modules surrounded by two
%% modules of nothing has no margin left for either, and readers do not
%% read the result.  See `paint/2'.

-export([paint/2]).

-export_type([symbol/0]).

%% A symbol as `micro_qr' answers with it: the size in modules, the bitmap
%% of them, and the map of what the coder settled on.  That map is what
%% tells the painter the version and the level of the symbol, and so how
%% much of it the recovery coding can bring back.
-type symbol() :: #{width => pos_integer(),
                    height => pos_integer(),
                    bitmap => bitstring(),
                    info => map()}.

%% The picture of a symbol as `micro_qr' answers with it — the width and
%% the height in modules and the bitmap of them, one bit per module — and
%% the settings `qr_decor' answers to: `scale', `shape', `gap', `eye',
%% `antialias', `background', `foreground' and `logo_modules'.  The answer
%% is the width and the height of the picture in pixels and its samples:
%% three bytes per pixel, the rows in order.
%%
%% Three settings of `qr_decor' are refused here.  A reader finds the
%% finder pattern by the ratio of the dark and light runs along the line it
%% scans, and a round eye cuts the outer rows of that pattern short — the
%% top row of a Micro QR symbol loses a module and a half on each hand, and
%% that row is where the timing pattern begins.  Symbols painted with a
%% round eye were not read by the readers we tried, while the same symbols
%% with `eye => rounded' were.  A place left for a logo is refused for the
%% same reason: on a symbol of 11 to 17 modules the tolerance a reader
%% spends on the shape of the modules and the narrow quiet zone is not left
%% over for a hole in the middle, and even a hole of three modules by three
%% of an M3 symbol — well inside what its recovery coding promises to bring
%% back — was not read by either of them.  And a gap wider than a fifth of
%% a module stops being read whatever the shape of the modules is: those
%% readers took the symbols of a fifth with a second attempt, and refused
%% the ones of a quarter and more, squares, discs and tracks alike.
-spec paint(symbol(), map()) -> {pos_integer(), pos_integer(), binary()}.
paint(#{width := _Width, height := _Height, bitmap := _Bitmap, info := _Info} = Symbol,
      Options) when not is_map(Options) ->
    error({invalid_options, Options});
paint(#{width := _Width, height := _Height, bitmap := _Bitmap, info := _Info} = Symbol,
      Options) ->
    case refused(Options) of
        false -> qr_decor:paint(Symbol, Options);
        Error -> error(Error)
    end;
paint(Symbol, _Options) ->
    error({invalid_symbol, Symbol}).

%% The first setting of `qr_decor' this engine will not take, if it takes
%% one at all.  The checks go from the one that destroys the symbol at
%% once to the one that only makes it hard to read.
-spec refused(map()) -> false | {atom(), atom(), term()}.
refused(Options) ->
    case maps:get(eye, Options, square) of
        circle ->
            {invalid_option, eye, circle};
        _ ->
            case maps:get(logo_modules, Options, undefined) of
                undefined ->
                    case maps:get(gap, Options, 0.0) of
                        Gap when Gap > 0.2 -> {invalid_option, gap, Gap};
                        _ -> false
                    end;
                Modules ->
                    {invalid_option, logo_modules, Modules}
            end
    end.
