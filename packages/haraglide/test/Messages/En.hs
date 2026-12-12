{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Messages.En where

import Haraglide.TH


$( haraglideLocale
    defaultSettings {
        settingsDirectory = "test/fixtures/messages"
        , settingsLocale = "en"
        , settingsBaseLocale = "en"
        }
 )
