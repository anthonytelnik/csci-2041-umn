
let _ =
  assert ( tautology_checker_option t1 = None );
  assert ( tautology_checker_option t2 = None );
  assert ( tautology_checker_option t3 = None );
  assert ( tautology_checker_option t4 = None );

  assert ( tautology_checker_option nt1 <> None );
  assert ( tautology_checker_option nt1 = 
             Some [ ("Q", false); ("P", false) ]  ||
           tautology_checker_option nt1 = 
             Some [ ("P", false); ("Q", false) ]  );

  assert ( match tautology_checker_option nt2 with
           | None -> false
           | Some s -> 
              List.mem (List.sort compare s)
                [ [ ("P", false); ("Q", false) ];
                  [ ("P", true) ; ("Q", false) ];
                  [ ("P", false); ("Q", true)  ]
                ] )

(* Similar tests as above, but calling try_option directly. *)
let _ =
  assert ( try_option [] (freevars t1) t1 = None );
  assert ( try_option [] (freevars t2) t2 = None );
  assert ( try_option [] (freevars t3) t3 = None );
  assert ( try_option [] (freevars t4) t4 = None );

  assert ( try_option [] (freevars nt1) nt1 <> None );
  assert ( try_option [] (freevars nt1) nt1 = 
             Some [ ("Q", false); ("P", false) ]  ||
           try_option [] (freevars nt1) nt1 = 
             Some [ ("P", false); ("Q", false) ]  );

  assert ( match try_option [] (freevars nt2) nt2 with
           | None -> false
           | Some s -> 
              List.mem (List.sort compare s)
                [ [ ("P", false); ("Q", false) ];
                  [ ("P", true) ; ("Q", false) ];
                  [ ("P", false); ("Q", true)  ]
                ] )
