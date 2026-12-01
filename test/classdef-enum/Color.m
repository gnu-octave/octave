classdef Color
  enumeration
    Red
    Green
    Blue
  endenumeration

  methods
    function w = isWarm (obj)
      w = (obj == Color.Red);
    endfunction
  endmethods
endclassdef
