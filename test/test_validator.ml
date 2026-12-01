open Allswap_address_validator

let () =
  let r1 = validate_address "ETH" "0xd8dA6BF26964aF9D7eEd9e03E53415D37aA96045" () in
  assert r1.valid;
  let r2 = validate_address "XRP" "rEb8TK3gBgk5auZkwc6sHnwrGVJH8DuaLh" () in
  assert (not r2.valid && r2.requires_memo);
  let r3 = validate_address "XRP" "rEb8TK3gBgk5auZkwc6sHnwrGVJH8DuaLh" ~memo:"104928173" () in
  assert r3.valid;
  assert (is_poisoning_lookalike "0xd8dA6BF26964aF9D7eEd9e03E53415D37aA96045" "0xd8dA000000000000000000000000000000006045");
  print_endline "All OCaml address validator tests passed!"
