classdef dconv_bug64739
  methods
    function d = double (obj)
      d = 42;
    endfunction
    function c = char (obj)
      c = "conv";
    endfunction
    function t = logical (obj)
      t = true;
    endfunction
  endmethods
endclassdef
