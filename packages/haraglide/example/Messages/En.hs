{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Messages.En where

import Haraglide.TH


$( haraglideLocale
    defaultSettings {
        settingsDirectory = "example/messages"
        , settingsLocale = "en"
        , settingsBaseLocale = "en"
        }
 )
