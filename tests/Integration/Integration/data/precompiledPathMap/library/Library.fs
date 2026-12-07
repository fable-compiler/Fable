module Library.Main

let greet (person: Person) = $"Hello {person.Name}"

let inline double (value: int) = value * 2
