- A class type (`@instanceOf`) coerces with `:>` to a class type in any
  module or package when it states that type's class and all its
  superclasses. Packages can each declare the part of a class such as the
  DOM's `Element` that they use, and explicitly coerce values to each other's
  declarations.
