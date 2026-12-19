function pcheck_bug64739 (x)
  if (x < 0)
    error ("pcheck_bug64739:negative", "pcheck_bug64739: negative value");
  endif
endfunction
