type props = {
  testOther?: bool,
  onPress?: OtherJsx.press => unit,
  children?: OtherJsx.element,
}

external someElement: OtherJsx.element => option<OtherJsx.element> = "%identity"
@module("other-dom") external jsx: (string, props) => OtherJsx.element = "jsx"
