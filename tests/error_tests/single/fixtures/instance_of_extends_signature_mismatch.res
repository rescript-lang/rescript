module M: {
  @instanceOf("Element") type element
} = {
  @instanceOf({name: "Element", extends: ["Node"]}) type element
}
