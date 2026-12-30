-module(upc_e_decor).

%% The decorator of a UPC-E symbol.  The human readable text of the symbology
%% stands the same way a UPC-A text does: the digit of the number system —
%% always the zero a UPC-E symbol carries in implicit form — outside the start
%% guard, the check digit outside the stop guard, and the six digits of the
%% symbol under the bars, three to each hand of the middle (GS1 5.2.5.3).  A
%% UPC-E symbol has no center guard: only the start and the special guard
%% reach below the body, so the split names `center => none' and the engine
%% cuts the two halves of the text at the middle of the bars.

-export([
         paint/2
        ]).


-spec paint(ean_decor:symbol(), map()) -> {pos_integer(), pos_integer(), binary()} | no_return().
paint(Symbol, Options) ->
    ean_decor:paint(Symbol, Options,
                    #{left_out => 1, left => 3, right => 3, right_out => 1,
                      left_out_offset => 5, right_out_offset => 5,
                      center => none}).
