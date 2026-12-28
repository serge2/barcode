-module(itf_decor).

%% The painting engine of the interleaved 2 of 5 decorators.  Those coders
%% answer with a single row of modules — the symbology has no guard columns
%% reaching below the body — and the engine paints that row larger, in the
%% colors a caller asks for, with the human readable digits written under it.
%%
%% The text is drawn in the OCR-B face the EAN decorators use, one size for
%% every character of it, and it stands in the middle of the width the bars
%% occupy: the space between the characters follows the size of a glyph, not
%% the width of the symbol, so a short text stays a short word.  The room a
%% group of characters has bounds the text from above only: a symbol of two
%% characters has a wide room and no right to a giant glyph, so the engine
%% also keeps the text under three tenths of the height of the bars — the
%% height rules the size, the width only guards it from overflowing the
%% symbol.  A caller who wants the letters smaller names `hri_size'; a bigger
%% size than half the height of the bars is refused, since the text may not
%% eat the room a scanner needs.  The standard
%% leaves the human readable interpretation of this symbology to the
%% application, so the engine only asks whether it is wanted at all.
%%
%% The bearer bars belong to the symbology, not to the row of modules: the
%% engine adds them itself, for the symbols that carry them and only for
%% those.  `bearer => full' closes the frame of an ITF-14 carton — the two
%% vertical bars at the ends of the row and the horizontal band above the
%% body and the one below it; `bearer => horizontal' draws the bands alone.
%% The digits of the text stand under the lower band, in the middle of the
%% room between the vertical bars.  GS1 5.3.2.4 asks the frame to surround the
%% symbol together with its quiet zones, and leaves at least 1.02 millimetre
%% between the lower band and the human readable characters — that is the gap
%% of one module the engine keeps.  A symbol of another symbology has no
%% bearer bars, and a bearer setting given to it is refused.
%%
%% The settings are:
%% the scale             - pixels per module
%% the bar_height        - the body of the bars, in modules
%% the bearer            - `full' for the frame of vertical and horizontal
%%                         bars, `horizontal' for the bands alone
%% the bearer_thickness  - the thickness of the bearer bars, in modules
%% the background        - the color of a light module
%% the foreground        - the color of a dark module and of the text
%% the hri               - whether to write the encoded digits under the bars
%% the hri_size          - the height of the letters, in modules, or `auto'

-export([paint/2, paint/3]).

-export_type([symbol/0]).

-type color() :: {0..255, 0..255, 0..255}.

%% A symbol as the coders of these symbologies answer with it: the size in
%% modules, the bitmap of them, and the map carrying the encoded text.
-type symbol() :: #{width => pos_integer(),
                    height => pos_integer(),
                    bitmap => bitstring(),
                    info => map()}.


%% The entry of a decorator whose symbology has no bearer bars: a bearer
%% setting given to it is refused, whatever the value.
-spec paint(symbol(), map()) -> {pos_integer(), pos_integer(), binary()} | no_return().
paint(Symbol, Options) ->
    paint(Symbol, Options, false).

%% The entry of a decorator whose symbology carries bearer bars.  The third
%% argument tells the engine the symbol supports them; the `bearer' and
%% `bearer_thickness' settings then choose the frame.
-spec paint(symbol(), map(), boolean()) -> {pos_integer(), pos_integer(), binary()} | no_return().
paint(#{height := 1, bitmap := Bitmap, info := Info}, Options, BearerSupported) ->
    check_bearer(Options, BearerSupported),
    O = check_size(check_colors(parse_options(Options))),
    Scale = maps:get(scale, O),
    BarHeight = maps:get(bar_height, O) * Scale,
    Foreground = maps:get(foreground, O),
    Background = maps:get(background, O),
    %% A symbol of another symbology carries no bearer bars, whatever the
    %% settings say; the settings of its own decorator were refused above.
    Mode = case BearerSupported of
               false -> none;
               true -> maps:get(bearer, O)
           end,
    Thickness = maps:get(bearer_thickness, O),
    %% The vertical bars are Thickness dark modules at each end of the row;
    %% `-1' in Thickness bits is all ones, the dark of the row.
    {Row, Columns} = case Mode of
                         full -> {<<-1:Thickness, Bitmap/bits, -1:Thickness>>, Thickness};
                         _ -> {Bitmap, 0}
                     end,
    Bearer = case Mode of
                 none -> 0;
                 _ -> Thickness * Scale
             end,
    ImageWidth = bit_size(Row) * Scale,
    Text = maps:get(text, Info, undefined),
    %% The height the letters may not exceed: three tenths of the bars by
    %% default, or the size a caller named.  The width of the symbol guards
    %% the text from overflowing it in either case.
    MaxHeight = case maps:get(hri_size, O) of
                    auto -> BarHeight * 3 div 10;
                    Modules -> Modules * Scale
                end,
    TextRows = text_rows(Text, Row, Scale, O, ImageWidth, Columns, MaxHeight),
    TextHeight = length(TextRows),
    Gap = case TextRows of
              [] -> 0;
              _ -> Scale
          end,
    Rows = lists:append(
             [[solid_row(ImageWidth, Foreground) || _ <- lists:seq(1, Bearer)],
              [bar_row(Row, Scale, Foreground, Background)
               || _ <- lists:seq(1, BarHeight)],
              [solid_row(ImageWidth, Foreground) || _ <- lists:seq(1, Bearer)],
              [solid_row(ImageWidth, Background) || _ <- lists:seq(1, Gap)],
              TextRows]),
    {ImageWidth, Bearer + BarHeight + Bearer + Gap + TextHeight,
     iolist_to_binary(Rows)};
paint(#{height := Height}, _Options, _BearerSupported) when Height =/= 1 ->
    error({invalid_symbol, Height});
paint(Symbol, _Options, _BearerSupported) ->
    error({invalid_symbol, Symbol}).

%%% ===================================================================
%%% The settings
%%% ===================================================================

-spec options() -> map().
options() ->
    #{scale => 4,
      bar_height => 30,
      bearer => full,
      bearer_thickness => 5,
      background => {255, 255, 255},
      foreground => {0, 0, 0},
      hri => false,
      hri_size => auto}.

-spec parse_options(map()) -> map().
parse_options(Options) ->
    maps:fold(fun check_option/3, options(), Options).

-spec check_option(atom(), term(), map()) -> map().
check_option(scale, Value, Acc) when is_integer(Value), Value >= 1, Value =< 64 ->
    Acc#{scale => Value};
check_option(bar_height, Value, Acc) when is_integer(Value), Value >= 1 ->
    Acc#{bar_height => Value};
check_option(hri, Value, Acc) when is_boolean(Value) ->
    Acc#{hri => Value};
check_option(hri_size, auto, Acc) ->
    Acc#{hri_size => auto};
check_option(hri_size, Value, Acc) when is_integer(Value), Value >= 1 ->
    Acc#{hri_size => Value};
check_option(bearer, full, Acc) ->
    Acc#{bearer => full};
check_option(bearer, horizontal, Acc) ->
    Acc#{bearer => horizontal};
check_option(bearer_thickness, Value, Acc) when is_integer(Value), Value >= 0, Value =< 64 ->
    Acc#{bearer_thickness => Value};
check_option(background, Value, Acc) ->
    check_color(background, Value, Acc);
check_option(foreground, Value, Acc) ->
    check_color(foreground, Value, Acc);
check_option(Name, Value, _Acc) ->
    error({invalid_option, Name, Value}).

%% The bars are the dark of the picture and the background its light, as the
%% symbology asks for; a picture where the bars are the lighter of the two is
%% not a symbol, however well the row of modules is scaled.
check_colors(#{foreground := Foreground, background := Background} = O) ->
    case shade(Foreground) < shade(Background) of
        true ->
            O;
        false ->
            error({invalid_option, contrast, #{foreground => Foreground,
                                               background => Background}})
    end.

%% How dark a color is, on the scale the lightness of a picture is usually
%% weighed on.
shade({R, G, B}) ->
    (2990 * R + 5870 * G + 1140 * B) div 10000.

%% The letters of the text may not eat the room a scanner needs: a size named
%% by a caller which is bigger than half the height of the bars is refused,
%% whatever the width of the symbol may allow.
check_size(#{hri_size := Modules, bar_height := BarHeight} = O) when Modules =< BarHeight div 2 ->
    O;
check_size(#{hri_size := auto} = O) ->
    O;
check_size(#{hri_size := Modules}) ->
    error({invalid_option, hri_size, Modules}).

%% The bearer bars belong to the symbology of the symbol, not to its settings:
%% a symbol which carries none refuses a bearer setting, whatever the value,
%% since a frame around a symbol which has no bearer bars is a lie on a
%% carton.  The settings of a symbol which carries them were checked by the
%% parser already.
check_bearer(_Options, true) ->
    ok;
check_bearer(Options, false) ->
    case maps:take(bearer, Options) of
        {Value, _Rest} ->
            error({invalid_option, bearer, Value});
        error ->
            case maps:take(bearer_thickness, Options) of
                {Value, _Rest} ->
                    error({invalid_option, bearer_thickness, Value});
                error ->
                    ok
            end
    end.


-spec check_color(atom(), term(), map()) -> map().
check_color(Name, Value, Acc) when is_tuple(Value), tuple_size(Value) == 3 ->
    case [C || C <- tuple_to_list(Value), not is_integer(C) orelse C < 0 orelse C > 255] of
        [] -> Acc#{Name => Value};
        _ -> error({invalid_option, Name, Value})
    end;
check_color(Name, Value, _Acc) ->
    error({invalid_option, Name, Value}).

%%% ===================================================================
%%% The painting
%%% ===================================================================

%% One row of the body: every module becomes a block of `Scale' pixels.
-spec bar_row(bitstring(), pos_integer(), color(), color()) -> iolist().
bar_row(Row, Scale, Foreground, Background) ->
    [lists:duplicate(Scale, color_bytes(module_color(Bit, Foreground, Background)))
     || <<Bit:1>> <= Row].

-spec module_color(0 | 1, color(), color()) -> color().
module_color(1, Foreground, _Background) -> Foreground;
module_color(0, _Foreground, Background) -> Background.

-spec solid_row(pos_integer(), color()) -> iolist().
solid_row(ImageWidth, Color) ->
    [color_bytes(Color) || _ <- lists:seq(1, ImageWidth)].

-spec color_bytes(color()) -> binary().
color_bytes({R, G, B}) ->
    <<R, G, B>>.

%%% ===================================================================
%%% The text under the bars
%%% ===================================================================

%% The rows of the human readable text: the characters of the symbol set in
%% the middle of the room the text has, in the largest size that fits it.  The face
%% knows the digits and the printable characters of Latin-1, so a text is
%% drawn as far as it speaks them; a character without a glyph — a control
%% character of a code 128, say — is left out, and a text made only of them
%% leaves the bars alone.
-spec text_rows(binary() | undefined, bitstring(), pos_integer(), map(),
                pos_integer(), non_neg_integer(), pos_integer()) -> [iolist()].
text_rows(undefined, _Bitmap, _Scale, _O, _ImageWidth, _BearerModules, _MaxHeight) ->
    [];
text_rows(Text, Bitmap, Scale, O, ImageWidth, BearerModules, MaxHeight) ->
    Chars = [C || C <- binary_to_list(Text), ocrb_font:index(C) =/= error],
    case maps:get(hri, O) of
        false ->
            [];
        true when Chars =:= [] ->
            [];
        true ->
            Span = text_span(Bitmap, Scale, BearerModules),
            %% the room the glyphs alone have: the gaps between them are a
            %% quarter of a glyph each, so the size is chosen for the glyphs
            %% and the gaps together fill the room, not the glyphs alone
            N = length(Chars),
            {X0, X1} = Span,
            Room = {X0, X0 + N * (X1 - X0) * 4 div (5 * N - 1)},
            {W, H} = ocrb_text:fit_size([{bars, Chars}], #{bars => Room}, MaxHeight),
            Placements = spread(Chars, Span, W),
            Glyphs = ocrb_text:glyphs(Placements, W, H),
            [blend_row(ocrb_text:row(R, Placements, W, Glyphs, ImageWidth),
                       maps:get(foreground, O), maps:get(background, O))
             || R <- lists:seq(0, H - 1)]
    end.

%% The room the text has: the width between the two vertical bearer bars, so
%% that the digits never sit over the frame.  Without a bearer zone the digits
%% go from the first dark module of the row to the last one, the quiet zone
%% left out.
-spec text_span(bitstring(), pos_integer(), non_neg_integer()) ->
        {non_neg_integer(), non_neg_integer()}.
text_span(Bitmap, Scale, BearerModules) when BearerModules > 0 ->
    {BearerModules * Scale, (bit_size(Bitmap) - BearerModules) * Scale};
text_span(Bitmap, Scale, 0) ->
    bars_span(Bitmap, Scale).

%% The width the bars occupy, in pixels: from the first dark module of the row
%% to the last one, the quiet zone left out.
-spec bars_span(bitstring(), pos_integer()) -> {non_neg_integer(), non_neg_integer()}.
bars_span(Bitmap, Scale) ->
    Dark = [M || {M, 1} <- lists:zip(lists:seq(0, bit_size(Bitmap) - 1),
                                     [B || <<B:1>> <= Bitmap])],
    {hd(Dark) * Scale, (lists:last(Dark) + 1) * Scale}.

%% The digits stand shoulder to shoulder in the middle of the room they have.
%% The space between them follows the size of the glyph, not the width of the
%% symbol: a short text stays a short word in the middle of the symbol rather
%% than a line of digits spread from edge to edge.  A text wide enough to fill
%% the room simply fills it.
-spec spread([char()], {non_neg_integer(), non_neg_integer()}, pos_integer()) ->
        [{non_neg_integer(), char()}].
spread(Digits, {X0, X1}, W) ->
    N = length(Digits),
    Gap = W div 4,
    Total = N * W + (N - 1) * Gap,
    From = X0 + max(0, (X1 - X0) - Total) div 2,
    [{From + I * (W + Gap), D}
     || {I, D} <- lists:zip(lists:seq(0, N - 1), Digits)].

%% One row of the text: the ink of the digits blended over the background.
-spec blend_row([0 .. 255], color(), color()) -> iolist().
blend_row(Coverage, Foreground, Background) ->
    [color_bytes(blend(Foreground, Background, C)) || C <- Coverage].

-spec blend(color(), color(), 0 .. 255) -> color().
blend({FR, FG, FB}, {BR, BG, BB}, C) ->
    {mix(FR, BR, C), mix(FG, BG, C), mix(FB, BB, C)}.

-spec mix(0 .. 255, 0 .. 255, 0 .. 255) -> 0 .. 255.
mix(F, B, C) ->
    B + (F - B) * C div 255.
