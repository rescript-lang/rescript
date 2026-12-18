@get_index @checked(lookupChecked)
external lookup: (dict<'a>, string) => option<'a> = ""

let first = (dict: dict<option<int>>) => dict->lookup("k")
