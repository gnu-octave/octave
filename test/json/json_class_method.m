classdef json_class_method
  properties
    text = '"own"';
  endproperties
  methods
    function obj = json_class_method (text)
      if (nargin > 0)
        obj.text = text;
      endif
    endfunction
    ## Return the property, or for "args" a description of the arguments.
    function r = jsonencode (obj, varargin)
      r = obj(1).text;
      if (strcmp (r, "args"))
        r = sprintf ('{"n":%d,"%s":%d,"%s":%d}', numel (obj), varargin{:});
      endif
    endfunction
  endmethods
endclassdef
