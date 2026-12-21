(* Native OCaml, positive inputs within the range of a 63-bit int. *)
let rec fib n = if n < 2 then n else fib (n - 1) + fib (n - 2)
let rec loop n acc =
  if n = 0 then acc else loop (n-1) (acc + n mod 7 * n)

type step = { x : int; count : int }
let rec steps st =
  if st.x <= 1 then st.count else
    steps { x = (if st.x mod 2 = 0 then st.x / 2 else 3 * st.x + 1);
            count = st.count + 1 }

let () =
  let n = read_int () in
  let acc = ref 0 in
  match Sys.argv.(1) with
  | "fib" -> print_int (fib n); print_newline ()
  | "loop" -> print_int (loop n 0); print_newline ()
  | "adt" ->
      for i = n downto 1 do
        acc := max !acc (steps {x = i; count = 0})
      done;
      Printf.printf "%d\n" !acc
  | "lists" ->
      for k = 0 to 39 do
        for i = n-k downto 1 do
          let x = 3*i in
          if x mod 2 = 0 then acc := !acc + x
        done
      done;
      Printf.printf "%d\n" !acc
  | _ -> invalid_arg "case"
