module Library.Main

let title (document: Browser.Types.Document) = document.title

let later (value: int) = promise { return value + 1 }
