classdef Coin
  enumeration
    Heads ()
    Tails ()
  endenumeration

  methods
    function c = char (obj)
      c = "coin";
    endfunction
  endmethods
endclassdef
