{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Messages.App where

import Haraglide.TH


$( haraglideLocale
    defaultSettings {
        settingsDirectory = "test/fixtures/messages"
        , settingsLocale = "ja"
        , settingsBaseLocale = "en"
        , settingsNamespace = ["app"]
        }
 )
