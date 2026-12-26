// Another class Middle, of the shapes.js in this directory

@instanceOf("Base")
type base

@module("./shapes.js") @instanceOf("Middle")
type middle = private base

@instanceOf("Beta")
type beta = private middle
