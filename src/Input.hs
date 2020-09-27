module Input (handleInput) where

import           Control.Lens
import qualified Graphics.Gloss.Interface.IO.Interact as Interact
import           World


keyDown :: Interact.KeyState -> Bool
keyDown Interact.Up   = False
keyDown Interact.Down = True

processKey :: Interact.Key -> Interact.KeyState -> PlayerCmds -> PlayerCmds
processKey (Interact.Char 'a') state input = input & moveLeft .~  keyDown state
processKey (Interact.Char 'd') state input = input & moveRight .~ keyDown state
processKey (Interact.Char 'k') state input = input & respawn .~ keyDown state
processKey (Interact.Char 'w') state input = input & jump .~ keyDown state
processKey (Interact.SpecialKey Interact.KeySpace) state input = input & jump .~ keyDown state
processKey (Interact.SpecialKey Interact.KeyEsc) state input = input & exit .~ keyDown state
processKey (Interact.MouseButton Interact.LeftButton) state input = input & shoot .~ keyDown state
processKey _ _ input                       = input

process :: Interact.Event -> World -> World
process (Interact.EventKey key state _ _) world = world & commands .~ processKey key state (world^.commands)
process (Interact.EventMotion vector) world = world & commands.aim .~ vector
process _ world = world

handleInput :: Interact.Event -> World -> IO World
handleInput event world = return $ process event world
