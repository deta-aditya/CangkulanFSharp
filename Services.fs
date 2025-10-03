namespace Services

open Domain

module GameDataGateway =

  type FindGameById = Game.GameId.T -> Async<Option<Game.T>>
  type FindPlayerById = Player.PlayerId.T -> Async<Option<Player.T>>

  type CreateGame = Game.T -> Async<Game.GameId.T>
  type SaveGame = Game.T -> Async<unit>

  type NextRandomInt = unit -> int
  type NextRandomIntWithMax = int -> int


module GameService =

  let private findGameById findGameByIdAsync gameId = 
    gameId 
    |> Game.GameId.create 
    |> findGameByIdAsync

  module NewGame =

    type NewGameRequest = unit
    
    type NewGameResponse = { gameId: int64 }
    
    type NewGameDependencies = {
      CreateGame: GameDataGateway.CreateGame
    }

    let newGame : NewGameDependencies -> NewGameRequest -> Async<NewGameResponse> =
      fun dependencies request -> async {
        let game = Game.init
        let! savedGame = dependencies.CreateGame game
        return { gameId = Game.GameId.value savedGame }
      }

  module AddPlayer =

    type AddPlayerRequest = {
      GameId: int64
      PlayerId: int64
    }
    
    type AddPlayerResponse = 
      | SuccessAddingPlayer
      | PlayerNotFound
      | GameNotFound
      | InvalidGameState

    type AddPlayerDependencies = {
      FindGameById: GameDataGateway.FindGameById
      FindPlayerById: GameDataGateway.FindPlayerById
      SaveGame: GameDataGateway.SaveGame
    }

    let addPlayer : AddPlayerDependencies -> AddPlayerRequest -> Async<AddPlayerResponse> =
      fun dependencies request -> async {
        let! game = findGameById dependencies.FindGameById request.GameId

        let! player =
          request.PlayerId
          |> Player.PlayerId.create
          |> dependencies.FindPlayerById

        match game, player with
        | None, _ -> 
          return GameNotFound
        | _, None -> 
          return PlayerNotFound
        | Some game, Some player ->
          match Game.addPlayer player game with
          | Some game ->
            do! dependencies.SaveGame game
            return SuccessAddingPlayer
          | None ->
            return InvalidGameState
      }
  
  module StartGame =

    type StartGameRequest = {
      GameId: int64
    }

    type StartGameResponse =
      | SuccessStartingGame
      | GameNotFound
      | InvalidGameState

    type StartGameDependencies = {
      FindGameById: GameDataGateway.FindGameById
      SaveGame: GameDataGateway.SaveGame
      NextRandomInt: GameDataGateway.NextRandomInt
      NextRandomIntWithMax: GameDataGateway.NextRandomIntWithMax
    }

    let startGame : StartGameDependencies -> StartGameRequest -> Async<StartGameResponse> =
      fun dependencies request -> async {
        let! game = findGameById dependencies.FindGameById request.GameId

        match game with
        | None ->
          return GameNotFound
        | Some game ->
          match Game.start dependencies.NextRandomInt dependencies.NextRandomIntWithMax game with
          | None ->
            return InvalidGameState
          | Some game ->
            do! dependencies.SaveGame game
            return SuccessStartingGame
      }
