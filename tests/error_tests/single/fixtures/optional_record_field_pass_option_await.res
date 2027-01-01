type options = {size?: int}

let f = async (small, a: promise<option<int>>, b) => {size: await (small ? a : b)}
