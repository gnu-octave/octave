function retval = callabove ()
  ## The private directory above a namespace must not be visible inside it.
  retval = false;
  try
    rootpriv ();
  catch
    retval = true;
  end_try_catch
endfunction
