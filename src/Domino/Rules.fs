namespace Domino

type Rules<'TState, 'TAction> =
    {
        start: Player list -> Result<'TState, string>
        actions: 'TState -> 'TAction list
        play: 'TAction -> 'TState -> Result<'TState, string>
    }
