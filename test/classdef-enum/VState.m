classdef VState
  properties
    Count = 0;
  endproperties

  methods
    function obj = bump (obj)
      obj.Count = obj.Count + 1;
    endfunction
  endmethods

  enumeration
    On
    Off
  endenumeration
endclassdef
