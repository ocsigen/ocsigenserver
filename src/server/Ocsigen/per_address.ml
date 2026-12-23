let counts : (Ipaddr.t, int) Hashtbl.t = Hashtbl.create 64

let group = function
  | Ipaddr.V4 _ as ip -> ip
  | Ipaddr.V6 v6 -> (
    match Ipaddr.v4_of_v6 v6 with
    | Some v4 -> Ipaddr.V4 v4
    | None -> Ipaddr.V6 (Ipaddr.V6.Prefix.network (Ipaddr.V6.Prefix.make 64 v6))
  )

let count ip = Option.value ~default:0 (Hashtbl.find_opt counts (group ip))

let acquire ~limit ip =
  let group = group ip in
  let n = Option.value ~default:0 (Hashtbl.find_opt counts group) in
  if limit > 0 && n >= limit
  then false
  else (
    Hashtbl.replace counts group (n + 1);
    true
  )

let release ip =
  let group = group ip in
  match Hashtbl.find_opt counts group with
  | Some n when n > 1 -> Hashtbl.replace counts group (n - 1)
  | Some _ | None -> Hashtbl.remove counts group
