type pressTag
type pressEvent = ReactSyntheticEvent.synthetic<pressTag>

// The function would return a value that isn't a DOM element
let target = (event: pressEvent) => event->ReactEvent.Synthetic.currentTarget
