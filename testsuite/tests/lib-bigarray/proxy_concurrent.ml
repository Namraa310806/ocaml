(* TEST *)

(* Regression test for https://github.com/ocaml/ocaml/issues/15522 :
   concurrent creation of subarrays of the same bigarray must publish
   the shared proxy atomically and keep its reference count correct. *)

open Bigarray

let ndom = max 2 (min 8 (Domain.recommended_domain_count ()))

let spawn_all f =
  let go = Atomic.make 0 in
  let domains =
    Array.init ndom (fun i ->
      Domain.spawn (fun () ->
        while Atomic.get go = 0 do Domain.cpu_relax () done;
        f i))
  in
  Atomic.set go 1;
  Array.map Domain.join domains

(* Spawn exactly [n] domains, so that tests depending on a fixed number of
   participants behave the same on machines with fewer recommended domains. *)
let spawn_n n f =
  let go = Atomic.make 0 in
  let domains =
    Array.init n (fun i ->
      Domain.spawn (fun () ->
        while Atomic.get go = 0 do Domain.cpu_relax () done;
        f i))
  in
  Atomic.set go 1;
  Array.iter (fun d -> ignore (Domain.join d)) domains

let () =
  (* Concurrent [Array1.sub] on a fresh parent: every domain races to
     publish the proxy.  Repeating the exercise hits both the winning
     and the losing compare-and-swap paths. *)
  for _ = 1 to 100 do
    let parent = Array1.create int8_unsigned c_layout 4096 in
    Array1.fill parent 0;
    for i = 0 to Array1.dim parent - 1 do
      parent.{i} <- i land 0xFF
    done;
    let subs = spawn_all (fun i -> Array1.sub parent (16 * i) 32) in
    Array.iteri (fun i sub ->
      assert (Array1.dim sub = 32);
      assert (sub.{0} = ((16 * i) land 0xFF));
      assert (sub.{31} = ((16 * i + 31) land 0xFF));
      (* writes through a subarray are visible through the parent *)
      sub.{1} <- 0xAB;
      assert (parent.{16 * i + 1} = 0xAB)
    ) subs
  done;

  (* Concurrent use of all four subarray operations on the same parent *)
  for _ = 1 to 50 do
    let parent = Array2.create int8_unsigned c_layout 64 64 in
    Array2.fill parent 42;
    spawn_n 4 (fun i ->
      match i with
      | 0 ->
        let sub = Array2.sub_left parent 1 32 in
        assert (Array2.dim1 sub = 32);
        assert (Array2.dim2 sub = 64);
        assert (sub.{0, 0} = 42)
      | 1 ->
        let slice = Array2.slice_left parent 1 in
        assert (Array1.dim slice = 64);
        assert (slice.{0} = 42)
      | 2 ->
        let reshaped =
          reshape (genarray_of_array2 parent) [|32; 128|]
        in
        assert (Genarray.num_dims reshaped = 2);
        assert (Genarray.get reshaped [|0; 0|] = 42)
      | _ ->
        let layout = Array2.change_layout parent fortran_layout in
        assert (Array2.dim1 layout * Array2.dim2 layout = 4096))
  done;

  (* Subarrays of subarrays share the proxy of the original array *)
  let parent = Array1.create int8_unsigned c_layout 256 in
  Array1.fill parent 3;
  let s1 = Array1.sub parent 0 128 in
  let s2 = Array1.sub s1 32 64 in
  let s3 = Array1.sub s2 8 16 in
  s3.{0} <- 9;
  assert (parent.{40} = 9);
  assert (s1.{40} = 9);
  assert (s2.{8} = 9);

  (* The shared data stays alive while any subarray is reachable, even
     after the parent and some subarrays have been collected. *)
  let keep = ref None in
  let () =
    let parent = Array1.create int8_unsigned c_layout 1024 in
    Array1.fill parent 5;
    let s1 = Array1.sub parent 0 512 in
    let s2 = Array1.sub parent 256 512 in
    s1.{0} <- 1;
    s2.{0} <- 2;
    keep := Some (s1, s2)
    (* [parent] is now unreachable *)
  in
  Gc.full_major ();
  (match !keep with
   | Some (s1, s2) ->
     assert (s1.{0} = 1);
     assert (s2.{0} = 2);
     (* [s1.{256}] and [s2.{0}] designate the same element *)
     s1.{256} <- 8;
     assert (s2.{0} = 8)
   | None -> assert false);

  (* A single remaining subarray keeps the data alive *)
  let keep = ref None in
  let () =
    let parent = Array1.create int8_unsigned c_layout 256 in
    Array1.fill parent 11;
    let dead = Array1.sub parent 0 128 in
    let alive = Array1.sub parent 128 128 in
    dead.{0} <- 1;
    alive.{0} <- 2;
    keep := Some alive;
    ignore dead
  in
  Gc.full_major ();
  (match !keep with
   | Some alive ->
     assert (alive.{0} = 2);
     alive.{5} <- 9;
     assert (alive.{5} = 9)
   | None -> assert false)
