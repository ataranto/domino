namespace Domino

type Rules<'TState, 'TAction, 'TError> =
    {
        start: Player list -> Result<'TState, 'TError>
        actions: 'TState -> 'TAction list
        play: 'TAction -> 'TState -> Result<'TState, 'TError>
    }
