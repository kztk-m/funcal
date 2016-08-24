all: Main.hs Converter.hs Lexer.hs Parser.hs 
	ghc -O --make Main

Lexer.hs : Lexer.x 
	alex -g Lexer.x

Parser.hs : Parser.y
	happy -gca Parser.y  

clean :
	rm -f *.o 
	rm -f *.hi 
	rm -f Parser.hs
	rm -f Lexer.hs 
	rm -f Main 
