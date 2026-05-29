module App.Juego

open System
open System.Threading

open App.Utils

type EstadoDeSprite = ///// agregamos tipo para el estado del sprite
| Vivo
| Muerto

type ProgramState =
| Running
| Terminated
| GameOver      // cambio importante aqui para agregar estado de GameOver
| Victoria      // cambio importante aqui para agregar estado de Victoria

type Misil = {
    X: int
    Y: int
}

type State = {
    ProgramState: ProgramState
    RedrawScreen: bool
    Tick: int
    Clock: int
    MonsterX: int
    MonsterY: int
    RockX: int
    RockY: int
    StartTick: int
    Misiles: Misil list ///// cambio importante aqui para agregar 
                        //la lista de misiles
    EnemigoX: int       // cambio importante aqui para agregar la 
    EnemigoY: int       //posicion del enemigo   

    MisilesEnemigos: Misil list  // agregando misiles enemigos    

    Vidas: int                      // cambio importante aqui para agregar vidas al jugador
    AlienEstado: EstadoDeSprite     // cambio importante aqui para agregar estado del alien
    EnemigoEstado: EstadoDeSprite   // cambio importante aqui para agregar estado del enemigo
    ColisionAlien: int        // cambio importante aqui para agregar contador de colisiones del alien
    ColisionEnemigo: int     // cambio importante aqui para agregar contador de colisiones del enemigo
}


let initialState = {
    ProgramState = Running
    RedrawScreen = true
    Tick = -1
    Clock = 0
    MonsterX = Console.BufferWidth/2
    MonsterY = Console.BufferHeight/2
    RockX = 5
    RockY = 0
    StartTick=0
    Misiles = [] ///// cambio importante aqui para inicializar
                 //// la lista de misiles vacia
    EnemigoX = Console.BufferWidth - 3   // cambio importante aqui para
    EnemigoY = Console.BufferHeight / 2  // agregar la posicion del enemigo
    MisilesEnemigos = []  // agregando la lista de misiles enemigos vacia

    Vidas = 6                       // cambio importante aqui para inicializar las vidas del jugador
    AlienEstado = Vivo              // cambio importante aqui para inicializar el estado del alien
    EnemigoEstado = Vivo            // cambio importante aqui para inicializar el estado del enemigo
    ColisionAlien = 0    // cambio importante aqui para agregar contador de colisiones del alien
    ColisionEnemigo = 0   //cambio importante aqui para agregar contador de colisiones del enemigo
}





let updateTick state =
    {state with Tick = state.Tick+1}

let updateClock state =
    if state.Tick <> 0 && state.Tick % 40 = 0 then
        {state with Clock=state.Clock+1;RedrawScreen=true}
    else
        state

let displayClock state =
    mostrarMensajeDerecha 1 ConsoleColor.Green $"{state.Clock}"
    state

////// CAMBIO AQUI PARA AGREGAR EXPLOSION CUANDO EL ALIEN MUERE
let displayMonster state =
    let sprite =
        if state.AlienEstado = Vivo then "👽"
        else "💥"
    mostrarMensaje state.MonsterX state.MonsterY ConsoleColor.Yellow sprite
    state
////////////////////////////////////////////////////    

let displayRock state =
    mostrarMensaje state.RockX state.RockY ConsoleColor.Red "🪨"
    state

let updateRock state =
    let t = float (state.Tick - state.StartTick)*0.025
    let y = 0.5*9.77*t**2.0
    let pixelY = min (Console.BufferHeight-1) (int (y*300.0/float Console.BufferHeight))
    if pixelY <> state.RockY then
        {state with RockY = pixelY;RedrawScreen=true}
    else
        state

/////////////// cambio, agregamos funcion para mover los misiles
/// 
let actualizarMisiles state =
    if state.Misiles <> [] then
        state.Misiles
        |> List.map (fun misil -> {misil with X = misil.X + 1})
        |> List.filter (fun misil -> misil.X < Console.BufferWidth - 2)
        |> fun nuevosMisiles ->
            {state with Misiles = nuevosMisiles; RedrawScreen = true}
    else
        state

//////// funcion para dibujar los misiles en pantalla
/// 
let displayMisiles state =
    state.Misiles
    |> List.iter (fun misil ->
        mostrarMensaje misil.X misil.Y ConsoleColor.Yellow "=>"
    )
    state
////// agregamos funcion onda seno  //////////////////////////////////
let actualizarEnemigo state =
    let t = float state.Tick * 0.08
    let centroY = Console.BufferHeight / 2
    let amplitud = float (Console.BufferHeight / 2 - 1)
    let nuevoY = centroY + int (amplitud * Math.Sin(t))
    {state with EnemigoY = nuevoY; RedrawScreen = true}

///////////////////////////////////////////////////////////////////////////////
///  funcion para dibujar enemigo en pantalla CON EXPOSION CUANDO MUERE
let displayEnemigo state =
    let sprite =
        if state.EnemigoEstado = Vivo then "👾"
        else "💥"
    mostrarMensaje state.EnemigoX state.EnemigoY ConsoleColor.Red sprite
    state

/////// FUNCION PARA MOSTRAR VIDAS EN PANTALLA/////////////////////////////////////
let displayVidas state =
    let corazones = String.replicate state.Vidas "❤"
    mostrarMensaje 0 0 ConsoleColor.Green $"Vidas: {corazones}"
    state
    

///////////////////////////////////////////////////////////////////////
/// 
///funcion para que el enemigo dispare misiles hacia el jugador////////////////////////
let dispararMisilesEnemigos state =
    if state.Tick % 10 = 0 then
        let nuevoMisil = {
            X = state.EnemigoX - 2
            Y = state.EnemigoY
        }
        {state with MisilesEnemigos = nuevoMisil :: state.MisilesEnemigos; RedrawScreen = true}
    else
        state
////////////////////////////////////////////////////////////////////
/// funcion para mover los misiles enemigos hacia la izquierda
let actualizarMisilesEnemigos state =
    if state.MisilesEnemigos <> [] then
        state.MisilesEnemigos
        |> List.map (fun misil -> {misil with X = misil.X - 1})
        |> List.filter (fun misil -> misil.X >= 0)
        |> fun nuevosMisiles ->
            {state with MisilesEnemigos = nuevosMisiles; RedrawScreen = true}
    else
        state

///////////////////////////////////////////////////////////////////777////////////////////////////
/// funcion para dibujar los misiles enemigos en pantalla
let displayMisilesEnemigos state =
    state.MisilesEnemigos
    |> List.iter (fun misil ->
        mostrarMensaje misil.X misil.Y ConsoleColor.Red "<="
    )
    state
///////////////////////////////////////////////////////////////////////////////////
/// 
/// FUNCION PARA DETECTAR COLISIONES CON EL ALIEN
let detectarColisionAlien state =
    state.MisilesEnemigos
    |> List.filter (fun misil -> 
        not (misil.Y = state.MonsterY && misil.X = state.MonsterX + 1))
    |> fun nuevosMisiles ->
        if nuevosMisiles.Length <> state.MisilesEnemigos.Length then
            let nuevasVidas = state.Vidas - 1
            {state with
                AlienEstado = Muerto
                MisilesEnemigos = nuevosMisiles
                RedrawScreen = true
                ColisionAlien = state.Tick
                Vidas = nuevasVidas
                ProgramState = if nuevasVidas <= 0 then GameOver else Running
            }
        else
            state
 ////////////////////////////////////////////////////////////////////////////////
 /// DETECTAR COLISIONES CON EL ENEMIGO
let detectarColisionEnemigo state =
    state.Misiles
    |> List.filter (fun misil -> 
        not (misil.Y = state.EnemigoY && misil.X = state.EnemigoX - 1))
    |> fun nuevosMisiles ->
        if nuevosMisiles.Length <> state.Misiles.Length then
            {state with
                EnemigoEstado = Muerto
                Misiles = nuevosMisiles
                RedrawScreen = true
                ColisionEnemigo = state.Tick
                ProgramState = Victoria
            }
        else
            state
//////////////////////////////////////////////////////////////////////////////////7
/// REVIVIR ALIEN DESPUES DE COLISION
let resetAlien state =
    if state.AlienEstado = Muerto && state.ProgramState = Running then
        let tiempo = state.Tick - state.ColisionAlien
        if tiempo >= 120 then
            {state with AlienEstado = Vivo; RedrawScreen = true}
        else
            state
    else
        state
/////////7  //////////////////////////////////////////////////////////7
///                
let redrawScreen state =
    if state.RedrawScreen then
        Console.Clear() 
        state
        |> displayClock
        |> displayVidas ///// agregamos la llamada a displayVidas para mostrar las vidas en pantalla
        |> displayMonster
        |> displayMisilesEnemigos  //agregamos la llamada a displayMisilesEnemigos
                          // para dibujar los misiles enemigos en pantalla

        |> displayMisiles  //agregamos la llamada a displayMisiles 
                           // para dibujar los misiles en pantalla

        |> displayRock

        |> displayEnemigo  //agregamos la llamada a displayEnemigo
                          // para dibujar el enemigo en pantalla
        |> fun s -> {s with RedrawScreen=false}
    else
        state

let updateClockKeyboard key state =
    match key with 
    | ConsoleKey.Escape -> 
        {state with ProgramState = Terminated}
    | _ -> state

let updateMonsterKeyboard key state =
    match key with 
    | ConsoleKey.UpArrow -> {state with MonsterY = max 0 (state.MonsterY-1)}
    | ConsoleKey.DownArrow -> {state with MonsterY = min (Console.BufferHeight-1) (state.MonsterY+1)}
    | ConsoleKey.LeftArrow -> { state with MonsterX = max 0 (state.MonsterX-1)}
    | ConsoleKey.RightArrow -> {state with MonsterX = min (Console.BufferWidth-2) (state.MonsterX+1)}

 /////// cambio importante aqui para disparar con la barra espaciadora
    | ConsoleKey.Spacebar ->                           ///
        let nuevoMisil = {
            X = state.MonsterX + 2
            Y = state.MonsterY
        }
        {state with Misiles = nuevoMisil :: state.Misiles}
 ////// hasta aqui       //////////

    | _ -> state
    |> fun s ->
        if s <> state then 
            {s with RedrawScreen = true}
        else
            state

let updateRockKeyboard key state =
    match key with 
    | ConsoleKey.Enter -> {state with RockY = 0;StartTick=state.Tick; RedrawScreen= true}
    | _ -> state
let processKeyboad state =
    if Console.KeyAvailable then 
        let k = Console.ReadKey true
        state 
        |> updateClockKeyboard k.Key
        |> updateMonsterKeyboard k.Key
        |> updateRockKeyboard k.Key
    else
        state

let mostrarGameOver() =
    Console.Clear()
    let msg = "💀 GAME OVER 💀"
    let msg2 = "Presiona cualquier tecla para continuar"
    mostrarMensaje ((Console.BufferWidth - msg.Length) / 2) (Console.BufferHeight / 2 - 1) ConsoleColor.Red msg
    mostrarMensaje ((Console.BufferWidth - msg2.Length) / 2) (Console.BufferHeight / 2 + 1) ConsoleColor.White msg2
    Console.ReadKey true |> ignore

let mostrarVictoria() =
    Console.Clear()
    let msg = "🏆 ¡GANASTE! 🏆"
    let msg2 = "Presiona cualquier tecla para continuar"
    mostrarMensaje ((Console.BufferWidth - msg.Length) / 2) (Console.BufferHeight / 2 - 1) ConsoleColor.Yellow msg
    mostrarMensaje ((Console.BufferWidth - msg2.Length) / 2) (Console.BufferHeight / 2 + 1) ConsoleColor.White msg2
    Console.ReadKey true |> ignore
//////////////////////////////////////////////////////////////////////

let rec mainLoop state =
    let newState =
        state
        |> updateTick
        |> updateClock
        |> actualizarMisiles  //agregamos la llamada a actualizarMisiles
                              // para mover los misiles en cada tick

        |> actualizarEnemigo  //agregamos la llamada a actualizarEnemigo   

        |> dispararMisilesEnemigos   //agregamos la llamada a dispararMisilesEnemigos
        |> actualizarMisilesEnemigos // para que el enemigo dispare misiles cada cierto tiempo

        |> detectarColisionAlien   // agregamos la llamada a detectarColisionAlien para detectar 
                                   // colisiones entre misiles enemigos y el alien
        |> detectarColisionEnemigo  // agregamos la llamada a detectarColisionEnemigo para
                                    //detectar colisiones entre misiles del jugador y el enemigo
        |> resetAlien
          

        |> processKeyboad
        |> updateRock
        |> redrawScreen
    match newState.ProgramState with
    | Running ->
        Thread.Sleep 25
        mainLoop newState
    | GameOver
    | Victoria
    | Terminated ->
        newState




////////////// CAMBIO LET MOSTRAR ///////////////////////////////////     
let mostrar() =
    try Console.CursorVisible <- false with _ -> ()
    let oldForeground = Console.ForegroundColor
    Console.Clear()

    let estadoFinal = initialState |> mainLoop

    Console.Clear()

    match estadoFinal.ProgramState with
    | GameOver ->
        mostrarGameOver()
    | Victoria ->
        mostrarVictoria()
    | _ -> ()

    try Console.CursorVisible <- true with _ -> ()
    Console.ForegroundColor <- oldForeground
    Console.Clear()