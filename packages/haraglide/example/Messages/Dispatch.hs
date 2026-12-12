{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Messages.Dispatch where

import Haraglide.TH


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "example/messages"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )
