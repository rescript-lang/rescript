// `promise` is only used by the wrapper generated for the async component
@@jsxConfig({version: 4, module_: "AsyncJsxModuleRuntime"})

module WithProps = {
  type props = {name: string}

  // Uses of a component with `componentWithProps` are not counted yet
  @live @jsx.componentWithProps
  let make = async (props: props) => AsyncJsxModuleRuntime.string(props.name)
}

Console.log(<WithProps name="a" />)
