
let validVarNames = ["a";"b";"c";"d";"e";"f";"g";"h";"i";"j";"k";"l";"m";"n";"o";"p";"q";"r";"s";"t";"u";"v";"w";"x";"y";"z"];;

let partition (input: string list) (bound : string) : string list list =
  let rec helper container currentList current = 
    match current with 
    | [] -> if currentList = [] then List.rev container else List.rev ((List.rev currentList):: container)
    | h :: t ->
      if h = bound then 
        helper ((List.rev currentList)::container) [] t 
      else 
        helper container (h::currentList) t
  in 
  helper [] [] input
;;

let buildCNF (input : string list) : (string * string) list list = 
  let rec sublist acc not currentList =
    match currentList with
    | [] -> (List.rev acc)
    | h::t -> 
      if h = "NOT" then
        sublist acc true t
      else
        if (List.mem h validVarNames) then 
          if not then
            sublist ((h,"NOT")::acc) false t
          else sublist ((h,"")::acc) false t
        else sublist acc false t
  in
  let rec helper container current = 
    match current with
    | [] -> (List.rev container)
    | h::t ->
      helper ((sublist [] false h)::container) t
  in
  helper [] (partition input "AND")
;;

let getVariables (input : string list) : string list = 
  let rec contains element inputlist  = 
    match inputlist with
    | [] -> false
    | h::t ->
      if element = h then true else contains element t
  in
  let rec helper acc current =
    match current with
    | [] -> (List.rev acc)
    | h::t -> 
      if contains h validVarNames then 
        if contains h acc then
          helper acc t
        else helper (h::acc) t
      else helper acc t
  in
  helper [] input
;;

let rec generateDefaultAssignments (varList : string list) : (string * bool) list = 
  match varList with 
  | [] -> []
  | h::t -> (h, false) :: generateDefaultAssignments t
;;

let rec generateNextAssignments (assignList : (string * bool) list) : (string * bool) list * bool = 
  let rec helper reversedList =
    match reversedList with
    | [] -> ([], true)
    | (var, value)::rest ->
      if value then
        let (updatedRest, carry) = helper rest in
        ((var, false)::updatedRest, carry)
      else ((var, true)::rest, false)
  in
  let (reversed, carry) = helper (List.rev assignList) in
  ((List.rev reversed), carry)
;;

let rec lookupVar (assignList : (string * bool) list) (str : string) : bool = 
  match assignList with
  | [] -> false
  | (var, value)::t -> 
    if var = str 
      then value
    else lookupVar t str
;;

let evaluateCNF (t : (string * string) list list) (assignList : (string * bool) list) : bool = 
  let rec recor currentList =
    match currentList with
    | [] -> false
    | (var, not)::t ->
      if not = "NOT" then
        if (lookupVar assignList var) then (recor t)
        else true
      else 
        if (lookupVar assignList var) then true 
        else (recor t)
  in
  let rec recand current = 
    match current with
    | [] -> true
    | h::t ->
      if (recor h) then (recand t)
      else false
  in
  (recand t)
;;

let satisfy (input : string list) : (string * bool) list =
  let rec helper assignList cnf =
    if (evaluateCNF cnf assignList) then assignList
    else
      let (newAssign, value) = generateNextAssignments assignList in
      if value then ("error", true)::[]
      else helper newAssign cnf
  in
  helper (generateDefaultAssignments (getVariables input)) (buildCNF input)
;;