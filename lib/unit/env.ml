let get k = match Sys.getenv_opt k with Some "" | None -> None | v -> v

let on k = match get k with Some v -> v <> "0" && String.lowercase_ascii v <> "false" | None -> false
