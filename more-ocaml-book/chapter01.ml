(*
  Chapter 1. Unravelling “Fold”

  Questions

  1. Write a function which, given a list of integers representing expenses, removes them from a budget,
  again represented by an integer.
 *)

let my_sum xs =
  List.fold_left (fun acc curr -> curr + acc) 0 xs

(*
  2. Calculate the length of a list using one of the fold_ functions.
*)

let my_len xs =
  List.fold_left (fun acc _ -> acc + 1) 0 xs

(*

  3. Use one of the fold_ functions to find the last element of list, if any. Behave sensibly if the list is
  empty.
*)

let my_last xs =
  List.fold_left (fun acc curr -> curr) 0 xs

(*
  4. Write a function to reverse a list, using one of the fold_ functions.
*)

let my_reverse xs =
  List.fold_left (fun acc curr -> curr :: acc) [] xs

(*
  5. Write a version of List.mem using one of the fold_ functions. Now setify can be defined entirely
  using folds.

*)

let my_mem x xs =
  List.fold_left (fun acc curr -> if x = curr then true else acc) false xs

(*
  6. Use a fold to write a function which, given a list of non-empty strings representing words, returns a
  single string where the words are separated by spaces. Comment on its efficiency.
*)

let my_concat sep xs =
  List.fold_left (fun acc curr -> if (String.trim curr) = "" then acc else acc ^ sep ^ curr) "" xs

(*
  7. Use fold_tree to write a function which calculates the maximum depth of a tree. What is its type?
*)

(*
  8. Compare the time efficiency of one or more of your functions with the system implementation of
  the same function (for example, our fold-based member function vs. List.mem) with regard to both
  computational complexity and actual time taken.
*)

(*
  9. Comment on whether the use of folds in each of Questions 1–7 is good style.
*)
