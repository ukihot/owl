{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Messages.Ja where

import Haraglide.TH


$( haraglideLocale
    defaultSettings {
        settingsDirectory = "test/fixtures/messages"
        , settingsLocale = "ja"
        , settingsBaseLocale = "en"
        }
 )
