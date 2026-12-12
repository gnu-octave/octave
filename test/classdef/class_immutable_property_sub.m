classdef class_immutable_property_sub < class_immutable_property_super
  properties
    a = 3;
  endproperties

  methods
    function obj = class_immutable_property_sub (varargin)
      obj@class_immutable_property_super (varargin{:});
    endfunction
  endmethods
endclassdef
