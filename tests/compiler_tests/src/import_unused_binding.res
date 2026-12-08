// The binding is unused, but the import still has to load the module
let preload = () => {
  let _p = import(Side_effect_free.a)
}
