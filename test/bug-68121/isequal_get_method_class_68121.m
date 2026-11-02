## The private getter rounds numbers.  Special inputs exercise errors,
## missing returns and recursive comparisons.  For "nested", other counts
## the remaining calls through nested cells.
classdef isequal_get_method_class_68121 < handle
  properties (Access = private)
    value
  endproperties

  properties
    other
  endproperties

  methods
    function obj = isequal_get_method_class_68121 (value, other)
      obj.value = value;
      obj.other = other;
    endfunction

    function value = get.value (obj)
      switch (obj.value)
        case "error"
          error ("get method failed");
        case "none"
          return;
        case "self"
          value = isequal (obj, isequal_get_method_class_68121 ("self", 5));
        case "nested"
          if (obj.other == 0)
            value = true;
            return;
          endif
          x = isequal_get_method_class_68121 ("nested", obj.other - 1);
          y = isequal_get_method_class_68121 ("nested", obj.other - 1);
          for i = 1:20
            x = {x};
            y = {y};
          endfor
          value = isequal (x, y);
        otherwise
          value = round (obj.value);
      endswitch
    endfunction
  endmethods
endclassdef
