val cycles : id:('a -> int) -> next:('a -> 'a list) -> 'a list -> ('a * 'a list) list

val messages
  :  type_name:string
  -> field:string
  -> id:('a -> int)
  -> next:('a -> 'a list)
  -> 'a list
  -> string list
