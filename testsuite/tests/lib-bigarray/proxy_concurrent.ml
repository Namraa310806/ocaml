(* TEST *)

(* Regression test for ocaml/ocaml#15522: subarrays created concurrently
   from multiple domains must share the parent's proxy atomically, and the
   shared data must stay alive while any subarray is reachable. *)

open Bigarray

(* Run [f i] on [n] domains released simultaneously by a start gate. *)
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
  (* All four subarray operations racing to install the proxy of the
     same parent. *)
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
        let reshaped = reshape (genarray_of_array2 parent) [|32; 128|] in
        assert (Genarray.num_dims reshaped = 2);
        assert (Genarray.get reshaped [|0; 0|] = 42)
      | _ ->
        let layout = Array2.change_layout parent fortran_layout in
        assert (Array2.dim1 layout * Array2.dim2 layout = 4096))
  done;

  (* [Array1.sub] on many parents, with two domains creating the two
     subarrays of each parent in lockstep so that both race to install
     the proxy. *)
  let n = 10_000 in
  let size = 4096 in
  let round () =
    let parents = Array.init n (fun _ ->
      let p = Array1.create int8_unsigned c_layout size in
      Array1.fill p 5; p) in
    let turn = Array.init 2 (fun _ -> Atomic.make (-1)) in
    let work me () =
      Array.init n (fun i ->
        Atomic.set turn.(me) i;
        while Atomic.get turn.(1 - me) < i do Domain.cpu_relax () done;
        Array1.sub parents.(i) 0 size) in
    let other = Domain.spawn (work 1) in
    let a = work 0 () in
    let b = Domain.join other in
    a, b
  in
  for _ = 1 to 3 do
    (* parents and one side of each pair become garbage *)
    let a = let a, _ = round () in a in
    Gc.full_major (); Gc.full_major ();
    let junk = Array.init n (fun _ ->
      let j = Array1.create int8_unsigned c_layout size in
      Array1.fill j 9; j) in
    (* the data of every surviving subarray must be intact *)
    Array.iter (fun s ->
      for k = 0 to size - 1 do
        if s.{k} <> 5 then
          (prerr_endline "FAIL: data freed while in use"; exit 1)
      done) a;
    ignore (Sys.opaque_identity junk)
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
