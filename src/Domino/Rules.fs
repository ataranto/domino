namespace Domino

type Rules<'TState, 'TAction> =
    abstract member start: Player list -> Result<'TState, string>
    abstract member actions: 'TState -> 'TAction list
    abstract member play: 'TAction -> 'TState -> Result<'TState, string>
