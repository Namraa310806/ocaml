(* TEST
   modules = "proxy_unproxied_stub.c";
*)

(* Regression test for the allocation-failure path of
   https://github.com/ocaml/ocaml/issues/15522 : a subarray whose proxy
   could not be allocated must not free (or unmap) the parent data when
   it is finalized. *)

open Bigarray

external unproxied_sub:
  (int, int8_unsigned_elt, c_layout) Array1.t -> int -> int ->
  (int, int8_unsigned_elt, c_layout) Array1.t
  = "caml_test_unproxied_sub"

let () =
  let parent = Array1.create int8_unsigned c_layout 64 in
  Array1.fill parent 7;
  let fake = unproxied_sub parent 8 16 in
  assert (Array1.dim fake = 16);
  assert (fake.{0} = 7);
  (* Several unproxied subarrays become unreachable and are finalized:
     none of them owns the parent's data. *)
  for _ = 1 to 4 do
    let tmp = unproxied_sub parent 16 16 in
    assert (tmp.{0} = 7)
  done;
  Gc.full_major ();
  Gc.full_major ();
  (* The parent's data must be intact *)
  assert (parent.{8} = 7);
  assert (parent.{16} = 7);
  parent.{9} <- 3;
  assert (parent.{9} = 3);
  (* [fake] is still usable *)
  assert (fake.{0} = 7);
  fake.{1} <- 4;
  assert (parent.{9} = 4)
