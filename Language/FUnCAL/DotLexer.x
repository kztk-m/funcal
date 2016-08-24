{
{-# OPTIONS_GHC -fno-warn-tabs #-}
module Language.FUnCAL.DotLexer where

import Data.Char
}

%wrapper "monad" 

$alpha   = [_a-zA-Z\200-\377] 
@ident   = $alpha ($alpha | [0-9])+
@integer = [0-9]+
@float   = '-'? ('.' [0-9]+ | [0-9]+ '.' [0-9]* )
@string  = \" ( ($printable # [\"]) | "\" [\"] )* \" -- "

@reserved = [nN][oO][dD][eE] | [eE][dD][gG][eE] |
            ([dD][iI]|[sS][uU][bB])?[gG][rR][aA][pP][hH] |
            [sS][tT][rR][iI][cC][tT]

tokens :-
  <0>          "/*" { beginComment }
  <comment>    "*/" { endComment } 
  <comment>    [.\n];

  <0> $white+;
  <0> "//".*;
  <0> "->"     { tok ( wrap $ const Arrow ) }
  <0> "--"     { tok ( wrap $ const Dash ) }
  <0> ";"      { tok ( wrap $ const SemiColon ) }
  <0> "{"      { tok ( wrap $ const LBrace ) }
  <0> "}"      { tok ( wrap $ const RBrace ) }
  <0> "["      { tok ( wrap $ const LBracket ) }
  <0> "]"      { tok ( wrap $ const RBracket ) }
  <0> ":"      { tok ( wrap $ const Colon ) }
  <0> ","      { tok ( wrap $ const Comma ) }
  <0> "="      { tok ( wrap $ const Equal ) }
  <0> @reserved { tok ( wrap $ Key . map toLower ) }
  <0> @integer { tok ( wrap $ Int . read) }
  <0> @float   { tok ( wrap $ Float . read ) }
  <0> @ident   { tok ( wrap String ) }
  <0> @string  { tok ( wrap $ String . unescapeQuote ) }

{
data Token = Token { offset :: !Int, line :: !Int, column :: !Int, symbol :: !Symbol } | EOF

data Symbol = SemiColon | LBrace | RBrace | LBracket | RBracket | Colon | Equal | Comma
            | Arrow | Dash 
            | Key String | Int Integer | Float Double | String String

instance Show Token where
  show (Token _ _ _ s) = show s
  show EOF             = "<EOF>"
  
instance Show Symbol where
  show SemiColon  = ";"
  show LBrace     = "{"
  show RBrace     = "}"
  show LBracket   = "["
  show RBracket   = "]"
  show Colon      = ":"
  show Comma      = "," 
  show Equal      = "="
  show Arrow      = "->"
  show Dash       = "--"
  show (Key k)    = k
  show (Int i)    = show i
  show (Float f)  = show f
  show (String s) = show s 

wrap :: (String -> Symbol) -> AlexPosn -> String -> Token
wrap f (AlexPn off l c) s
  = Token off l c (f s)

unescapeQuote (_:s) = go s
  where
    go [s]            = []
    go ('\\':'"': ss) = '"' : go ss
    go (c:ss)         = c : go ss 
    

beginComment :: AlexAction Token 
beginComment _ _ = do
  alexSetStartCode comment
  alexMonadScan

endComment :: AlexAction Token
endComment _ _ = do
  alexSetStartCode 0
  alexMonadScan

getAlexPosn :: Alex AlexPosn
getAlexPosn = Alex $ \s -> Right (s, alex_pos s)

tok :: (AlexPosn -> String -> Token) -> AlexAction Token
tok f (pos, _, _, str) len = do
  return $ f pos (take len str)  
  

alexEOF = return EOF    
}
 
