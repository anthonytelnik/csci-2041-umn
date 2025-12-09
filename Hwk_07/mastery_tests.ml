
let _ =
  assert ( tautology_checker_excn t1 = None );
  assert ( tautology_checker_excn t2 = None );
  assert ( tautology_checker_excn t3 = None );
  assert ( tautology_checker_excn t4 = None );

  assert ( tautology_checker_excn nt1 <> None );
  assert ( tautology_checker_excn nt1 = 
             Some [ ("Q", false); ("P", false) ] ||
           tautology_checker_excn nt1 =
             Some [ ("P", false); ("Q", false) ] );

  assert ( match tautology_checker_excn nt2 with
           | None -> false
           | Some s -> 
              List.mem (List.sort compare s)
                [ [ ("P", false); ("Q", false) ];
                  [ ("P", true) ; ("Q", false) ];
                  [ ("P", false); ("Q", true)  ]
                ] )
(* Similar tests as above, but calling try_option directly. *)
let _ =
  assert ( try_exception [] (freevars t1) t1 = () );
  assert ( try_exception [] (freevars t2) t2 = () );
  assert ( try_exception [] (freevars t3) t3 = () );
  assert ( try_exception [] (freevars t4) t4 = () );


   assert ( try try_exception [] (freevars nt1) nt1; false with
           | FoundCounterExample s -> true );

   assert ( try try_exception [] (freevars nt1) nt1; false with
           | FoundCounterExample s -> 
              ( List.sort compare s = [ ("P", false); ("Q", false) ]) );

   assert ( try try_exception [] (freevars nt2) nt2; false with
           | FoundCounterExample s -> 
              List.mem (List.sort compare s)
                [ [ ("P", false); ("Q", false) ];
                  [ ("P", true) ; ("Q", false) ];
                  [ ("P", false); ("Q", true)  ]
                ] )

