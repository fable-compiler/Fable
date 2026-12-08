module Other

let inline viaDeep (value: int) = Deep.viaBoth value + Deep.own value
