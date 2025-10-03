namespace Domain

module Card =
  type Suit = 
    | Diamonds = 0 
    | Clubs = 1 
    | Hearts = 2 
    | Spades = 3

  type Rank = 
    | Two = 0 
    | Three = 1 
    | Four = 2 
    | Five = 3 
    | Six = 4 
    | Seven = 5 
    | Eight = 6 
    | Nine = 7 
    | Ten = 8 
    | Jack = 9 
    | Queen = 10 
    | King = 11 
    | Ace = 12

  type T = Card of Suit * Rank

  let private reflectEnum<'a>  = 
    System.Enum.GetValues
    >> Seq.cast<'a>
    >> List.ofSeq

  let all () = 
    let suits = reflectEnum<Suit> typeof<Suit>
    let ranks = reflectEnum<Rank> typeof<Rank>

    List.allPairs suits ranks 
      |> List.map Card

module Player =
  module PlayerId =
    type T = private PlayerId of int64
    let create id = PlayerId id
    let empty = PlayerId 0
    let value (PlayerId id) = id

  type T = private Player of id:PlayerId.T * name:string

  let create id name =
    Player (id, name)

  let id (Player (playerId, _)) =
    playerId

module Deck =
  type T = private Deck of Card.T list

  let init = Deck (Card.all ())

  let empty = Deck ([])

  let shuffle nextRandomInt (Deck cards) =
    cards
    |> List.sortBy (fun _ -> nextRandomInt ())
    |> Deck

  let splitDealAndDrawPile numberOfCards numberOfPlayers (Deck cards) =
    let cardsForPlayers, cardsForDrawPile = List.splitAt (numberOfPlayers * numberOfCards) cards
    Deck cardsForPlayers, Deck cardsForDrawPile

  let dealOnIndex index amount (Deck cards) =
    cards 
    |> List.skip (index * amount) 
    |> List.take amount 
    |> Deck

module Hands =
  type T = private Hands of Map<Player.PlayerId.T, Deck.T>

  let empty = Hands Map.empty

  let init players =
    players
    |> List.map Player.id
    |> List.map (fun playerId -> playerId, Deck.empty)
    |> Map.ofList
    |> Hands

  let deal numberOfDealtCards handedCards (Hands hands) =
    hands
    |> Map.toList
    |> List.mapi (fun index (playerId, _) -> playerId, Deck.dealOnIndex index numberOfDealtCards handedCards)
    |> Map.ofList
    |> Hands

module Round =
  type private RoundPayload = {
    Number: int
    FirstPlayerId: Player.PlayerId.T
    PlayArea: Map<Player.PlayerId.T, Card.T>
  }

  type T = private Round of RoundPayload

  let firstRound nextRandomIntWithMax players =
    let playerIds = List.map Player.id players

    Round {
      Number = 1
      FirstPlayerId = playerIds 
        |> List.tryItem (nextRandomIntWithMax players.Length)
        |> Option.defaultValue (List.head playerIds)
      PlayArea = Map.empty
    }

module Game =
  module GameId =
    type T = private GameId of int64
    let create id = GameId id
    let empty = GameId 0
    let value (GameId id) = id

  type GameState = 
    | Unstarted 
    | Started 
    | Finished

  type T = {
    Id: GameId.T
    State: GameState
    Rounds: Round.T list
    Players: Player.T list
    DrawPile: Deck.T
    DiscardPile: Deck.T list
    Hands: Hands.T
  }

  let numberOfDealtCards = 7

  let private isEnoughPlayersForStarting { Players = players } =
    players.Length >= 2

  let init = 
    {
      Id = GameId.empty
      State = Unstarted
      Rounds = List.empty
      Players = List.empty
      DrawPile = Deck.empty
      DiscardPile = List.empty
      Hands = Hands.empty
    }
  
  let addPlayer player = function
    | { State = Unstarted; Players = players } as game ->
      Some { game with Players = player :: players }
    | _ -> 
      None

  let start nextRandomInt nextRandomIntWithMax = function
    | { State = Unstarted; Players = players } as game when isEnoughPlayersForStarting game ->
      let handedCards, drawPile =
        Deck.init
        |> Deck.shuffle nextRandomInt
        |> Deck.splitDealAndDrawPile numberOfDealtCards players.Length

      let hands = 
        players
        |> Hands.init 
        |> Hands.deal numberOfDealtCards handedCards
      
      let rounds =
        players
        |> Round.firstRound nextRandomIntWithMax
        |> List.singleton 

      Some { game with State = Started; DrawPile = drawPile; Hands = hands; Rounds = rounds }
    | _ ->
      None
