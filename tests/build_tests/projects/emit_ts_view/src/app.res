module Text = {
  type props = {children?: Pocket.element}

  @module("@pocketjs/framework/solid/components")
  external make: Pocket.component<props> = "Text"
}

module View = {
  type props = {
    @as("class") className?: string,
    focusable?: bool,
    children?: Pocket.element,
  }

  @module("@pocketjs/framework/solid/components")
  external make: Pocket.component<props> = "View"
}

module ActionHandler = {
  type props = {button: int, onPress: unit => unit}

  @module("@pocketjs/framework/solid/components")
  external make: Pocket.component<props> = "ActionHandler"
}

type buttons = {@as("CROSS") cross: int}

@module("@pocketjs/framework/input")
external btn: buttons = "BTN"

@module("./app")
external count: unit => int = "count"

@module("./app")
external click: unit => unit = "click"

let default = () =>
  <View className="w-full h-full flex-col bg-[#123456] gap-[4]" focusable={true}>
    <ActionHandler button=btn.cross onPress={() => click()} />
    <Text>{Pocket.int(count())}</Text>
  </View>
