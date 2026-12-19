classdef Rgb
  properties
    R
    G
    B
  endproperties

  methods
    function obj = Rgb (r, g, b)
      obj.R = r;
      obj.G = g;
      obj.B = b;
    endfunction
  endmethods

  enumeration
    Red (255, 0, 0)
    Crimson (255, 0, 0)
    Green (0, 255, 0)
  endenumeration
endclassdef
