module Shell.Action(Action (..)) where

data Action a = Quit | Do a