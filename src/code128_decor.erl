-module(code128_decor).

%% The decorator of a code 128 symbol.  The coder answers with a single row of
%% modules, and this module hands it to `itf_decor', the engine that scales a
%% row and paints it in the colors a caller asks for.  The human readable text
%% of a code 128 is the text itself, and the OCR-B face of the engine carries
%% the printable characters of Latin-1: the control characters of the code have
%% no glyph and are left out.

-export([
         paint/2
        ]).


-spec paint(itf_decor:symbol(), map()) -> {pos_integer(), pos_integer(), binary()} | no_return().
paint(Symbol, Options) ->
    itf_decor:paint(Symbol, Options).
