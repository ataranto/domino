namespace Domino

module Game =
    let start (rules: Rules<'State, 'Action, 'Error>) players = rules.start players
    let actions (rules: Rules<'State, 'Action, 'Error>) state = rules.actions state
    let play (rules: Rules<'State, 'Action, 'Error>) action state = rules.play action state
