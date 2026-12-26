-module(ocrb_font).
%% The OCR-B digit masters used by `ean_decor' for the human readable text.
%%
%% The EAN and UPC standards ask for the monospace OCR-B face for the digits
%% under the bars.  Erlang has no built-in way to rasterise a .ttf or .otf, so
%% the ten digits were rendered once, offline, from the OCR-B font into fixed
%% CELL_W x CELL_H grayscale cells.  Those cells are kept as an ordinary image,
%% priv/ocrb_font.png: the ten of them side by side in one strip, so they are
%% easy to look at and easy to grow, say with the letters Code128 will one day
%% need.  The strip is read and decoded when this module is loaded, and the
%% cells are packed into the binary `masters/0' hands out.  A cell stores the
%% coverage of each pixel, 255 being full ink and 0 the background, so the
%% decorator can shrink a cell to any size with area averaging and get smooth,
%% antialiased digits.
%%
%% The font is "OCR-B" by Raisty (https://github.com/raisty/OCR-B), licensed
%% under the SIL Open Font License 1.1; see LICENSE-OCR-B in the repository
%% root.  The image is rendered from that font; scripts/ocrb_font.py regenerates
%% it.

-on_load(init/0).

-export([masters/0, cell_w/0, cell_h/0]).

-define(CELL_W, 57).
-define(CELL_H, 64).
-define(FONT_PNG, "ocrb_font.png").

%% The width of a digit cell, in pixels of the master.
-spec cell_w() -> pos_integer().
cell_w() ->
    ?CELL_W.

%% The height of a digit cell, in pixels of the master.
-spec cell_h() -> pos_integer().
cell_h() ->
    ?CELL_H.

%% The masters, 0 to 9, each ?CELL_W wide and ?CELL_H down, row major, one byte
%% of coverage per pixel, all packed into a single binary: the master of the
%% digit D starts at the offset D * ?CELL_W * ?CELL_H.
-spec masters() -> binary().
masters() ->
    persistent_term:get(?MODULE).

%% Reads the strip from the PNG in priv/ and packs the cells into the masters
%% binary, so that they are ready before this module is used.  The strip is the
%% cells side by side, each ?CELL_W wide and ?CELL_H down.
init() ->
    Path = filename:join(code:priv_dir(barcode), ?FONT_PNG),
    {Width, Height, grayscale, 8, Strip} = png:load(Path),
    case {Width rem ?CELL_W, Height} of
        {0, ?CELL_H} ->
            persistent_term:put(?MODULE, pack(Strip, Width, Width div ?CELL_W)),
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