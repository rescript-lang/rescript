type seed = int
external hash_mix_int: (seed, int) => seed = "%hash_mix_int"
external hash_mix_string: (seed, string) => seed = "%hash_mix_string"
external hash_final_mix: seed => seed = "%hash_final_mix"

let hashInt = x => hash_final_mix(hash_mix_int(0, x + x + 1))
let hashString = x => hash_final_mix(hash_mix_string(0, x))
