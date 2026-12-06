module MaxHeap = Pqueue.MakeMax(
  struct
    type t = int * int
    let compare (i1, _) (i2, _) =
      Int.compare i1 i2
  end)

module MinHeap = Pqueue.MakeMin(
  struct
    type t = int * int
    let compare (i1, _) (i2, _) =
      Int.compare i1 i2
  end)

let run () =
  let open Stdlib in
  (* let ic = open_in "../../input/d1/short_input" in *)
  let ic = open_in "../../input/d1/input" in

  let max_heap = MaxHeap.create () in
  let min_heap = MinHeap.create () in

  Printf.printf "---------> Day 1\n%!";

  let rec read_input biggest values : int * int list =
    match input_line ic with
    | line -> begin
        match int_of_string_opt line with
        | Some i ->
          read_input (Int.max biggest i) (values @ [i])
        | None ->
          close_in ic;
          (biggest, values)
      end
    | exception End_of_file ->
      close_in ic;
      (biggest, values)
  in

  let (biggest, values) = read_input 0 [] in

  let a = Array.make (biggest + 1) 0 in

  let rec count values =
    match values with
    | head :: rest ->
      a.(head) <- a.(head) + 1;
      count rest
    | [] -> ()
  in

  let () = count values in

  for i = 0 to biggest do
    if not (a.(i) == 0) then begin
      MaxHeap.add max_heap (a.(i), i);
      MinHeap.add min_heap (a.(i), i)
    end
  done;

  let (_, v1) = (Option.value (MaxHeap.pop_max max_heap) ~default:(0, 0)) in
  let (_, v2) = (Option.value (MaxHeap.pop_max max_heap) ~default:(0, 0)) in
  let (_, v3) = (Option.value (MaxHeap.pop_max max_heap) ~default:(0, 0)) in

  let answer = v1 * v2 * v3 in

  Printf.printf "P1 answer: %d\n%!" answer;

  let (_, v1) = (Option.value (MinHeap.pop_min min_heap) ~default:(0, 0)) in
  let (_, v2) = (Option.value (MinHeap.pop_min min_heap) ~default:(0, 0)) in
  let (_, v3) = (Option.value (MinHeap.pop_min min_heap) ~default:(0, 0)) in

  let answer = v1 * v2 * v3 in
  Printf.printf "P2 answer: %d\n\n%!" answer;
