-module(ocrb_font).
%% The OCR-B masters the decorators draw the human readable text with.
%%
%% The EAN and UPC standards ask for the monospace OCR-B face for the digits
%% under the bars, and a code 128 carries a whole text in the same face.
%% Erlang has no built-in way to rasterise a .ttf or .otf, so the glyphs were
%% rendered once, offline, from the OCR-B font into fixed CELL_W x CELL_H
%% grayscale cells.  Those cells are kept as an ordinary image,
%% priv/ocrb_font.png: all of them side by side in one strip, so they are easy
%% to look at and easy to grow.  The strip is read and decoded when this module
%% is loaded, and the cells are packed into the binary `masters/0' hands out.
%% A cell stores the coverage of each pixel, 255 being full ink and 0 the
%% background, so the decorator can shrink a cell to any size with area
%% averaging and get smooth, antialiased glyphs.
%%
%% The order of the cells is the order `index/1' hands out, and
%% scripts/ocrb_font.py renders them in it: the ten digits first, then the
%% printable characters of Latin-1 by codepoint.  Every glyph stands on one
%% baseline inside its cell, so a line of letters and digits keeps its line;
%% `ink/1' says which rows of the cell a glyph actually covers, and that is how
%% a line of text is cropped to the band it needs — the digits of an EAN fill
%% the cell as they always did, while a text with a `p' or a `q' grows downward
%% and nothing else.
%%
%% The font is "OCR-B" by Raisty (https://github.com/raisty/OCR-B), licensed
%% under the SIL Open Font License 1.1; see LICENSE-OCR-B in the repository
%% root.  The image is rendered from that font; scripts/ocrb_font.py regenerates
%% it.

-on_load(init/0).

-export([masters/0, cell_w/0, cell_h/0, glyph_order/0, index/1, ink/1]).

-define(CELL_W, 57).
-define(CELL_H, 106).
-define(FONT_PNG, "ocrb_font.png").

%% The width of a glyph cell, in pixels of the master.
-spec cell_w() -> pos_integer().
cell_w() ->
    ?CELL_W.

%% The height of a glyph cell, in pixels of the master.  The digits of an EAN
%% stand on the baseline of row 82: fifteen rows above them are the room an
%% accent needs, twenty-four below the room a descender needs, and the first
%% and the last row of the cell carry no ink at all, which is how a glyph that
%% does not fit shows up.
-spec cell_h() -> pos_integer().
cell_h() ->
    ?CELL_H.

%% The characters of the strip, in the order of its cells.
-spec glyph_order() -> [char()].
glyph_order() ->
    lists:seq($0, $9) ++ lists:seq(16#20, 16#7E) ++
    [C || C <- lists:seq(16#A0, 16#FF), C =/= 16#AD].

%% The masters, one per character of `glyph_order/0', each ?CELL_W wide and
%% ?CELL_H down, row major, one byte of coverage per pixel, all packed into a
%% single binary: the master of the character whose index is I starts at the
%% offset I * ?CELL_W * ?CELL_H.
-spec masters() -> binary().
masters() ->
    persistent_term:get(?MODULE).

%% The map from a character to its index and to the rows of its ink.
-spec table() -> #{char() => {non_neg_integer(), non_neg_integer(), non_neg_integer()}}.
table() ->
    persistent_term:get({?MODULE, table}).

%% The index of a character in the masters, or error when the face has no
%% glyph for it.
-spec index(char()) -> {ok, non_neg_integer()} | error.
index(Char) ->
    case maps:get(Char, table(), undefined) of
        undefined -> error;
        {I, _Top, _Bottom} -> {ok, I}
    end.

%% The rows of the cell a character covers: the ink of the glyph runs from
%% Top down to Bottom, not including it.  A space covers nothing, and answers
%% with an empty band.
-spec ink(char()) -> {ok, {non_neg_integer(), non_neg_integer()}} | error.
ink(Char) ->
    case maps:get(Char, table(), undefined) of
        undefined -> error;
        {_I, Top, Bottom} -> {ok, {Top, Bottom}}
    end.

%% Reads the strip from the PNG in priv/ and packs the cells into the masters
%% binary, so that they are ready before this module is used.  The strip is the
%% cells side by side, each ?CELL_W wide and ?CELL_H down.
init() ->
    Path = filename:join(code:priv_dir(barcode), ?FONT_PNG),
    {Width, Height, grayscale, 8, Strip} = png:load(Path),
    Order = glyph_order(),
    case {Width div ?CELL_W, Width rem ?CELL_W, Height} of
        {Length, 0, ?CELL_H} when Length =:= length(Order) ->
            persistent_term:put(?MODULE, pack(Strip, Width, Length)),
            persistent_term:put({?MODULE, table}, glyph_table(Order, Strip, Width)),
            ok;
        Other ->
            error({ocrb_font, {unexpected_strip_size, {Width, Height}, Other}})
    end.

%% The cells of the strip, packed into one binary in order.
pack(Strip, StripW, Cells) ->
    list_to_binary([cell(Strip, StripW, D) || D <- lists:seq(0, Cells - 1)]).

%% One cell of the strip: its ?CELL_H rows, each ?CELL_W wide, taken from the
%% column the cell sits in.
cell(Strip, StripW, D) ->
    X0 = D * ?CELL_W,
    list_to_binary([binary:part(Strip, Y * StripW + X0, ?CELL_W)
                    || Y <- lists:seq(0, ?CELL_H - 1)]).

%% The map from a character to its index and to the rows its ink covers.  The
%% band is read back out of the strip rather than stored beside it, so the
%% image stays the only source of the face.
glyph_table(Order, Strip, StripW) ->
    lists:foldr(fun({I, Char}, Acc) ->
                        {Top, Bottom} = ink_rows(Strip, StripW, I),
                        maps:put(Char, {I, Top, Bottom}, Acc)
                end, maps:new(), lists:zip(lists:seq(0, length(Order) - 1), Order)).

%% The first and the last row of a cell that carries ink, the last one not
%% included.  An empty cell answers with an empty band.
-spec ink_rows(binary(), pos_integer(), non_neg_integer()) ->
        {non_neg_integer(), non_neg_integer()}.
ink_rows(Strip, StripW, I) ->
    Rows = [Y || Y <- lists:seq(0, ?CELL_H - 1), row_has_ink(Strip, StripW, I, Y)],
    case Rows of
        [] -> {?CELL_H, ?CELL_H};
        _ -> {hd(Rows), lists:last(Rows) + 1}
    end.

%% Whether a row of a cell carries any ink at all.
row_has_ink(Strip, StripW, I, Y) ->
    Row = binary:part(Strip, Y * StripW + I * ?CELL_W, ?CELL_W),
    lists:any(fun(P) -> P > 0 end, binary_to_list(Row)).
