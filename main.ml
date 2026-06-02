
(* State of external world *)
type world = {
    ostream: string;
    istream: string
}

(* World transformer (monad) *)
type 'a worldT = world -> 'a * world

let return (x: 'a): 'a worldT = fun w -> (x, w)

(* Compose world transformers *)
let ( >>= ) (m: 'a worldT) 
            (f: 'a -> 'b worldT): 'b worldT = 
                fun w -> let (ares, w1) = m w in f ares w1

(* Function which takes a string and creates a world transformer
    which prints a string *)
let println (str: string): unit worldT = 
    fun w -> ((), {ostream = w.ostream ^ str ^ "\n"; istream = w.istream})

(* Function which takes nothing and creates a world transformer 
   which modifies teh world and returns a string from it *)
let readln (): string worldT =
    fun w -> (w.istream, {ostream = w.ostream; istream = ""})

let main (): unit worldT =
    println "What is your name?" >>= fun _ ->
    readln () >>= fun name ->
    println ("Hello, " ^ name)

(* Suppose this is a state of the world at the start of execution
   it's "passed" as an argument to this programm 
   
   Suppose user INTEND to type "Aboba" in terminal, since I am myself determinist, I believe what with full state of teh world we can assume
   what user will type it just by initial state, so that's it :) *)
let initial_world: world = {ostream = ""; istream = "Aboba"}

(* Entry point which is virtually takes current state of the world and returns modified state of the world *)
let () = 
    print_endline
    (let (_, world) = (main () initial_world) in world.ostream)
