function r = bug64739_args_dotted (m, b, c)
  arguments
    m containers.Map
    b (1,1) pkg_bug64739.sub.dotted_bug64739 {mustBeNonempty}
    c pkg_bug64739.events.kw_bug64739
  endarguments
  r = m.Count;
endfunction
