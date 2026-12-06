{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

module Spec.Tests.Lua.Display (tests) where

import Data.String.Interpolate
import Data.Text (Text)
import Test.Sandwich as Sandwich
import TestLib.JupyterRunnerContext
import TestLib.JupyterTypes


tests :: (HasJupyterRunnerContext context, JupyterRunnerMonad m) => Text -> SpecFree context m ()
tests kernel = describe "Display" $ do
  it "publishes text/html" $
    displayDatasShouldSatisfy kernel [i|ilua.display.display(ilua.display.html("<b>hi</b>"))|] $ \datas ->
      mimeTexts (MimeType "text/html") datas `shouldBe` ["<b>hi</b>"]

  it "publishes text/latex" $
    displayDatasShouldSatisfy kernel [i|ilua.display.display(ilua.display.latex("$x^2$"))|] $ \datas ->
      mimeTexts (MimeType "text/latex") datas `shouldBe` ["$x^2$"]

  it "publishes text/plain" $
    displayDatasShouldSatisfy kernel [i|ilua.display.display(ilua.display.plain_text("just text"))|] $ \datas ->
      mimeTexts (MimeType "text/plain") datas `shouldBe` ["just text"]

  it "escapes a payload containing quotes and newlines" $
    displayDatasShouldSatisfy kernel [__i|ilua.display.display(ilua.display.html('<p class="x">a\\nb</p>'))|] $ \datas ->
      mimeTexts (MimeType "text/html") datas `shouldBe` ["<p class=\"x\">a\nb</p>"]

  it "publishes several outputs from one cell, in order" $
    displayDatasShouldSatisfy kernel [__i|ilua.display.display(ilua.display.html("<i>first</i>"))
                                          ilua.display.display(ilua.display.html("<i>second</i>"))|] $ \datas ->
      mimeTexts (MimeType "text/html") datas `shouldBe` ["<i>first</i>", "<i>second</i>"]

  it "shows a display object on a cell's last line as its result" $
    executeResultsShouldSatisfy kernel [i|ilua.display.html("<b>hi</b>")|] $ \datas ->
      mimeTexts (MimeType "text/html") datas `shouldBe` ["<b>hi</b>"]
