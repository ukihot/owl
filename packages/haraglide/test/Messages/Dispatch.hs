{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Messages.Dispatch where

import Haraglide.TH


$( haraglideDispatcher
    defaultSettings {
        settingsDirectory = "test/fixtures/messages"
        , settingsBaseLocale = "en"
        }
    ["en", "ja"]
 )
