@instanceOf("Animal") type animal

// An empty list of superclasses is not allowed: it would say nothing the
// string form doesn't, and over a class type it would skip the check that
// the list is that type's
@instanceOf({name: "Dog", extends: []})
type dog = private animal
