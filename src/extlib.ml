(* Use these rather than Stdlib.min, which is polymorphic and goes through generic comparison. *)
module Int = struct
  include Int

  let[@inline] min3 x y z = min (min x y) z
end

module List = struct
  include List
  
  (** Compute the Levenshtein distance of two lists. *)
  let levenstein s t =
    let n = List.length t in
    let rec aux d' d s i =
      match s with
      | x::s ->
         d.(0) <- i;
         List.iteri
           (fun j y ->
             let c = if x = y then 0 else 1 in
             d.(j+1) <- Int.min3 (d'.(j+1)+1) (d.(j)+1) (d'.(j)+c)
           ) t;
         aux d d' s (i+1)
      | [] -> d'.(n)
    in
    let d' = Array.init (n+1) (fun j -> j) in
    let d = Array.make (n+1) 0 in
    aux d' d s 1

  (** All pairs of elements, each pair listed once, in list order. *)
  let rec pairs = function
    | x::l -> (List.map (fun y -> (x,y)) l)@(pairs l)
    | [] -> []
end

module String = struct
  include String

  (** Compute the Levenshtein distance of two strings. If it is at least [limit], return [limit]. *)
  (* See https://en.wikipedia.org/wiki/Levenshtein_distance *)
  let levenstein ?(limit=max_int) s t =
    let m = String.length s in
    let n = String.length t in
    (* Compute next row d from previous row d'. *)
    let rec aux d' d i =
      if i > m then Int.min limit d'.(n) else
        (
          d.(0) <- i;
          let si = s.[i-1] in
          (* minimum over the row *)
          let dmin = ref i in
          (* d.(j-1) and d'.(j-1) *)
          let left = ref i in
          let diag = ref d'.(0) in
          for j = 1 to n do
            let up = d'.(j) in
            let c = if si = t.[j-1] then 0 else 1 in
            let x = Int.min3
                      (up+1)       (* deletion *)
                      (!left+1)    (* insertion *)
                      (!diag+c) in (* substitution *)
            d.(j) <- x;
            left := x;
            diag := up;
            dmin := Int.min !dmin x
          done;
          if !dmin >= limit then limit else aux d d' (i+1)
        )
    in
    let d' = Array.init (n+1) (fun j -> j) in
    let d = Array.make (n+1) 0 in
    aux d' d 1
end

module File = struct
  (** Read a whole file. *)
  let read fname =
    let ic = open_in fname in
    let len = in_channel_length ic in
    let ans = really_input_string ic len in
    close_in ic;
    ans
end
