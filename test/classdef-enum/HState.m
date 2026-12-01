classdef HState < handle
  properties
    Count = 0;
  endproperties

  methods
    function bump (obj)
      obj.Count = obj.Count + 1;
    endfunction
  endmethods

  enumeration
    On
    Off
  endenumeration
endclassdef
