let _ =
  assert (freevars t1 = ["P"]);
  assert (freevars t2 = ["P"]);
  assert (freevars t3 = ["P"; "Q"]);
  assert (freevars t4 = ["P"; "Q"]);

  assert (freevars nt1 = ["P"; "Q"]);
  assert (freevars nt2 = ["P"; "Q"]);
  assert (freevars nt3 = ["P"; "Q"; "R"])

let _ =
  assert (eval (And ( Prop "P", Prop "Q")) [("P",true); ("Q",false)] =
            false);
  assert (eval (And ( Prop "P", Prop "Q")) [("P",true); ("Q",true)] =
            true);

  assert (eval t1 [("P", true)] = true);
  assert (eval t1 [("P", false)] = true);

  assert (eval t2 [("P", true); ("Q", true)] = true);
  assert (eval t2 [("P", true); ("Q", false)] = true);
  assert (eval t2 [("P", false); ("Q", true)] = true);
  assert (eval t2 [("P", false); ("Q", false)] = true);

  assert (eval t3 [("P", true); ("Q", true)] = true);
  assert (eval t3 [("P", true); ("Q", false)] = true);
  assert (eval t3 [("P", false); ("Q", true)] = true);
  assert (eval t3 [("P", false); ("Q", false)] = true)

