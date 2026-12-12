-- | The pure summary choice of @add_conversation@ (conversation-summarization,
-- tasks 2.1 and 2.2): the fallback order, the provider-reply cleaning and
-- the prompt.
module Graphos.UseCase.ConversationSummarySpec (spec) where

import qualified Data.Text as T
import Test.Hspec
import Test.QuickCheck

import Graphos.UseCase.Conversation

answer500 :: T.Text
answer500 = T.pack (take 500 (cycle "LoginService validates the session token. "))

spec :: Spec
spec = describe "Graphos.UseCase.Conversation summaries" $ do
  describe "chooseSummary" $ do
    it "keeps a non-empty answer_summary, whatever the provider said" $ do
      chooseSummary 100 "q" "given" answer500 (Just (Right "llm text"))
        `shouldBe` ("given", SummaryProvided)
      chooseSummary 100 "q" "given" "" Nothing `shouldBe` ("given", SummaryProvided)

    it "uses the provider reply when there is no summary and an answer" $
      chooseSummary 100 "q" "" answer500 (Just (Right "Auth goes through LoginService."))
        `shouldBe` ("Auth goes through LoginService.", SummaryLLM)

    it "falls back to the first 200 characters of the answer without a provider" $
      chooseSummary 100 "q" "" answer500 Nothing
        `shouldBe` (T.take 200 answer500, SummaryAnswerExcerpt)

    it "falls back to the excerpt on a provider error or an empty reply" $ do
      chooseSummary 100 "q" "" answer500 (Just (Left "boom"))
        `shouldBe` (T.take 200 answer500, SummaryAnswerExcerpt)
      chooseSummary 100 "q" "" answer500 (Just (Right "  \n "))
        `shouldBe` (T.take 200 answer500, SummaryAnswerExcerpt)

    it "uses the question when there is neither summary nor answer" $ do
      chooseSummary 100 "How does auth work?" "" "" Nothing
        `shouldBe` ("How does auth work?", SummaryQuestion)
      chooseSummary 100 "How does auth work?" "  " "  " (Just (Right "ignored"))
        `shouldBe` ("How does auth work?", SummaryQuestion)

    it "never yields an empty summary for a non-empty question" $
      property $ \q s a r ->
        let question = "q" <> T.pack q
            reply = fmap T.pack (either (Left . T.pack) Right r)
        in not (T.null (fst (chooseSummary 100 question (T.pack s) (T.pack a) (Just reply))))

    it "names every source" $
      map summarySourceName [minBound .. maxBound]
        `shouldBe` ["provided", "llm", "answer_excerpt", "question"]

  describe "summaryProviderWanted" $ do
    it "asks only a configured provider, without summary, with an answer" $ do
      summaryProviderWanted True "" "an answer" `shouldBe` True
      summaryProviderWanted False "" "an answer" `shouldBe` False
      summaryProviderWanted True "given" "an answer" `shouldBe` False
      summaryProviderWanted True "" "   " `shouldBe` False

  describe "cleanProviderSummary" $ do
    it "collapses whitespace and trims" $
      cleanProviderSummary 100 "  Auth goes\n\nthrough   LoginService. \n"
        `shouldBe` Just "Auth goes through LoginService."

    it "caps the reply at four characters per token" $
      fmap T.length (cleanProviderSummary 10 (T.replicate 100 "word ")) `shouldSatisfy` maybe False (<= 40)

    it "drops a leading <think> block" $
      cleanProviderSummary 100 "<think>\nThe user asks about auth.\nLet me answer.\n</think>\n\nAuth goes through LoginService."
        `shouldBe` Just "Auth goes through LoginService."

    it "drops several leading <think> blocks" $
      cleanProviderSummary 100 "<think>a</think> <think>b</think> Summary here."
        `shouldBe` Just "Summary here."

    it "drops the text before a stray closing </think>" $
      cleanProviderSummary 100 "reasoning without an opening tag</think> Auth uses JWT."
        `shouldBe` Just "Auth uses JWT."

    it "treats an unterminated <think> block as no summary" $
      cleanProviderSummary 100 "<think>still thinking about it" `shouldBe` Nothing

    it "keeps a <think> mention that is not a leading block" $
      cleanProviderSummary 100 "Explains why <think> tags appear." `shouldBe` Just "Explains why <think> tags appear."

    it "removes wrapping quotes and backticks" $ do
      cleanProviderSummary 100 "\"Auth goes through LoginService.\"" `shouldBe` Just "Auth goes through LoginService."
      cleanProviderSummary 100 "'Auth goes through LoginService.'" `shouldBe` Just "Auth goes through LoginService."
      cleanProviderSummary 100 "`LoginService.validate`" `shouldBe` Just "LoginService.validate"
      cleanProviderSummary 100 "```\nAuth goes\nthrough LoginService.\n```" `shouldBe` Just "Auth goes through LoginService."
      cleanProviderSummary 100 "<think>x</think> \" Auth uses JWT. \"" `shouldBe` Just "Auth uses JWT."

    it "keeps inner quotes and unmatched ones" $ do
      cleanProviderSummary 100 "Uses \"Bearer\" tokens." `shouldBe` Just "Uses \"Bearer\" tokens."
      cleanProviderSummary 100 "\"Bearer\" tokens are used" `shouldBe` Just "\"Bearer\" tokens are used"

    it "treats wrapping quotes around nothing as no summary" $
      cleanProviderSummary 100 "\"  \"" `shouldBe` Nothing

    it "treats a blank reply as no summary" $
      cleanProviderSummary 100 " \n\t " `shouldBe` Nothing

  describe "summaryPrompt" $ do
    it "matches the snapshot" $
      summaryPrompt 100 "How does auth work?" "Auth goes through LoginService." `shouldBe` T.unlines
        [ "Summarise what the answer below teaches about the code, in one or two sentences (at most 100 tokens)."
        , "Name the modules, functions or files involved. Reply with the summary only: no preamble, no markdown, no quotes."
        , ""
        , "Question:"
        , "How does auth work?"
        , ""
        , "Answer:"
        , "Auth goes through LoginService."
        ]

    it "truncates the question and the answer to their budgets" $ do
      let p = summaryPrompt 100 (T.replicate 5000 "q") (T.replicate 50000 "a")
      T.count "q" p `shouldBe` summaryPromptQuestionChars + T.count "q" (summaryPrompt 100 "" "")
      T.count "[truncated]" p `shouldBe` 2
      T.length p `shouldSatisfy` (< summaryPromptQuestionChars + summaryPromptAnswerChars + 400)
