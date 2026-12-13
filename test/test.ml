open Extlib

let () =
  print_string "Testing Levenshtein... ";
  assert (String.levenstein "kitten" "sitting" = 3);
  assert (String.levenstein "ca" "abc" = 3);
  assert (String.levenstein "uninformed" "uniformed" = 1);
  assert (String.levenstein ~limit:2 "a" "bbbb" = 2);
  assert (String.levenstein ~limit:1 "" "abc" = 1);
  assert (String.levenstein ~limit:2 "abcd" "xyz" = 2);
  assert (String.levenstein ~limit:5 "kitten" "sitting" = 3);
  print_endline "done."
