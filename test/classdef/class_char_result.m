classdef class_char_result
  properties
    r = {};
  endproperties
  methods
    function obj = class_char_result (r)
      obj.r = r;
    endfunction
    function varargout = char (obj)
      varargout = obj.r;
    endfunction
  endmethods
endclassdef
