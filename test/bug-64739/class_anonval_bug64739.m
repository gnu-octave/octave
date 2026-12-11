classdef class_anonval_bug64739
  properties
    p {@(x) mustBePositive (x)} = 1;
  endproperties
endclassdef
