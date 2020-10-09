{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleInstances     #-}

module Input.Process (processInput) where

import           Control.Lens
import           Data.Monoid                          (mconcat)
import           Data.Semigroup                       (First (..))
import           Geometry
import qualified Graphics.Gloss.Interface.IO.Interact as Interact
import           Input
import           Menu
import           Text.Printf
import           Vector
import           World

keyDown :: Interact.KeyState -> Bool
keyDown Interact.Up   = False
keyDown Interact.Down = True

processGameKey :: Interact.Key -> Interact.KeyState -> Input -> Input
processGameKey (Interact.Char 'a') state input = input & moveLeft .~  keyDown state
processGameKey (Interact.Char 'd') state input = input & moveRight .~ keyDown state
processGameKey (Interact.Char 'k') state input = input & respawn .~ keyDown state
processGameKey (Interact.Char 'w') state input = input & jump .~ keyDown state
processGameKey (Interact.Char 'q') state input = input & fastExit .~ keyDown state
processGameKey (Interact.SpecialKey Interact.KeySpace) state input = input & jump .~ keyDown state
processGameKey (Interact.SpecialKey Interact.KeyBackspace) state input = input & fastExit .~ keyDown state
processGameKey (Interact.SpecialKey Interact.KeyEsc) state input = input & pause .~ keyDown state
processGameKey (Interact.MouseButton Interact.LeftButton) state input = input & shoot .~ keyDown state
processGameKey _ _ input                       = input

processGameMotion :: Vector -> World -> World
processGameMotion vector world = world & commands.aim .~ vector

processGameEvent :: Interact.Event -> World -> IO World
processGameEvent (Interact.EventKey key state _ _) world =
  return $ world & commands .~ processGameKey key state (world^.commands)
processGameEvent (Interact.EventMotion vector) world = return $ processGameMotion vector world
processGameEvent _ world = return world

processMenuClick :: Vector -> World -> IO World
processMenuClick pos world = do
  printf "Clicked %s: %s\n" (show pos) (show maybeAction)
  return $ world & menu.selection .~ maybeAction
  where
    maybeAction :: Maybe PauseMenuAction
    maybeAction = getFirst <$> mconcat (map maybeClick (world^.menu.buttons))
    maybeClick :: Button a -> Maybe (First a)
    maybeClick button
      | pointInRect pos (button^.rect) = Just (First (button^.action))
      | otherwise = Nothing

processMenuEvent :: Interact.Event -> World -> IO World
processMenuEvent (Interact.EventKey (Interact.SpecialKey Interact.KeyEsc) Interact.Down _ _) world =
  return $ world & commands.unpause .~ True
processMenuEvent (Interact.EventKey (Interact.MouseButton Interact.LeftButton) Interact.Down _ pos) world =
  processMenuClick pos world
processMenuEvent _ world = return world

processInput :: Interact.Event -> World -> IO World
processInput event world
  | world^.paused = processMenuEvent event world
  | otherwise = processGameEvent event world
