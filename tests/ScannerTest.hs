-- unit test module..
module ScannerTest where
    import Tokens
    import Scanner  
    import Test.HUnit    
    import Tokens 
    import Parser
    
    -- name of test, expected () got ()

    -- single character testing..
    testDOT = TestCase (assertEqual "dot" [TOKEN DOT "." NONE 1, TOKEN EOF "eof" NONE 1] (scanTokens "."))
    testLEFTPAREN = TestCase (assertEqual "left parenthesis" [TOKEN LEFT_PAREN "(" NONE 1, TOKEN EOF "eof" NONE 1] (scanTokens "("))
    testRIGHTPAREN = TestCase (assertEqual "right parenthesis" [TOKEN RIGHT_PAREN ")" NONE 1, TOKEN EOF "eof" NONE 1] (scanTokens ")"))
    testLEFTBRACE = TestCase (assertEqual "left brace" [TOKEN LEFT_BRACE "{" NONE 1, TOKEN EOF "eof" NONE 1] (scanTokens "{"))
    testRIGHTBRACE = TestCase (assertEqual "right brace" [TOKEN RIGHT_BRACE "}" NONE 1, TOKEN EOF "eof" NONE 1] (scanTokens "}"))
    testComma = TestCase (assertEqual "comma" [TOKEN COMMA "," NONE 1, TOKEN EOF "eof" NONE 1] (scanTokens ","))
    testMinus = TestCase (assertEqual "minus" [TOKEN MINUS "-" NONE 1, TOKEN EOF "eof" NONE 1] (scanTokens "-"))
    testPlus = TestCase (assertEqual "plus" [TOKEN PLUS "+" NONE 1, TOKEN EOF "eof" NONE 1] (scanTokens "+"))
    testSemicolon = TestCase (assertEqual "semicolon" [TOKEN SEMICOLON ";" NONE 1, TOKEN EOF "eof" NONE 1] (scanTokens ";"))
    testStar = TestCase (assertEqual "star" [TOKEN STAR "*" NONE 1, TOKEN EOF "eof" NONE 1] (scanTokens "*"))
    testEqual = TestCase (assertEqual "equal" [TOKEN EQUAL "=" NONE 1, TOKEN EOF "eof" NONE 1] (scanTokens "="))
    testLess = TestCase (assertEqual "less than" [TOKEN LESS "<" NONE 1, TOKEN EOF "eof" NONE 1] (scanTokens "<"))
    testGreater = TestCase (assertEqual "greater than" [TOKEN GREATER ">" NONE 1, TOKEN EOF "eof" NONE 1] (scanTokens ">"))
    testBang = TestCase (assertEqual "bang" [TOKEN BANG "!" NONE 1, TOKEN EOF "eof" NONE 1] (scanTokens "!"))
    testSlash = TestCase (assertEqual "slash" [TOKEN SLASH "/" NONE 1, TOKEN EOF "eof" NONE 1] (scanTokens "/"))

    -- Two character testing:
    testEqualEqual = TestCase (assertEqual "equalEqual" [TOKEN EQUAL_EQUAL "==" NONE 1, TOKEN EOF "eof" NONE 1] (scanTokens "=="))
    testLessEqual = TestCase (assertEqual "lessEqual" [TOKEN LESS_EQUAL "<=" NONE 1, TOKEN EOF "eof" NONE 1] (scanTokens "<="))
    testGreaterEqual = TestCase (assertEqual "greaterEqual" [TOKEN GREATER_EQUAL ">=" NONE 1, TOKEN EOF "eof" NONE 1] (scanTokens ">="))
    testBangEqual = TestCase (assertEqual "bangEqual" [TOKEN BANG_EQUAL "!=" NONE 1, TOKEN EOF "eof" NONE 1] (scanTokens "!="))

    -- comments, identifiers, strings, whitespaces etc..
    testComment = TestCase (assertEqual "comment" [TOKEN EOF "eof" NONE 1] (scanTokens "//"))
    testWhiteSpace = TestCase (assertEqual "whitespace" [TOKEN EOF "eof" NONE 1] (scanTokens " "))
    testIdentifier = TestCase (assertEqual "ID " [TOKEN IDENTIFIER "a" (ID "a") 1,TOKEN EOF "eof" NONE 1] (scanTokens "a"))
    testString = TestCase (assertEqual "string" [TOKEN STRING "Hello world\n" (STR "Hello world\n") 2, TOKEN EOF "eof" NONE 2] (scanTokens "\"Hello world\n\"  "))
    testString2 = TestCase (assertEqual "string2" [TOKEN STRING "Hello world" (STR "Hello world") 1, TOKEN EOF "eof" NONE 1] (scanTokens "\"Hello world\""))
    testNewline = TestCase (assertEqual "newline" [TOKEN EOF "eof" NONE 2] (scanTokens "\n"))
    testID = TestCase (assertEqual "identifier" [TOKEN IDENTIFIER "a" (ID "a") 1,TOKEN EOF "eof" NONE 1] (scanTokens "a"))
    testNumbers = TestCase (assertEqual "numbers" [TOKEN NUMBER "1" (NUM 1.0) 1, TOKEN NUMBER "1.1" (NUM 1.1) 1, TOKEN NUMBER "11.1" (NUM 11.1) 1, TOKEN NUMBER "1.1" (NUM 1.1) 1,
                                                  TOKEN DOT "." NONE 1,TOKEN NUMBER "1" (NUM 1.0) 1, TOKEN EOF "eof" NONE 1] (scanTokens "1 1.1 11.1 1.1.1 "))
    testID_ = TestCase (assertEqual "id _" [TOKEN IDENTIFIER "_" (ID "_") 1,TOKEN EOF "eof" NONE 1] (scanTokens "_"))
    -- Keywords
    testClass = TestCase (assertEqual "class" [TOKEN CLASS "class" NONE 1,TOKEN EOF "eof" NONE 1] (scanTokens "class"))
    testAnd = TestCase (assertEqual "and" [TOKEN AND "and" NONE 1,TOKEN EOF "eof" NONE 1] (scanTokens "and"))
    testElse = TestCase (assertEqual "else" [TOKEN ELSE "else" NONE 1,TOKEN EOF "eof" NONE 1] (scanTokens "else"))
    testFalse = TestCase (assertEqual "false" [TOKEN FALSE "false" FALSE_LIT 1,TOKEN EOF "eof" NONE 1] (scanTokens "false"))
    testFun = TestCase (assertEqual "fun" [TOKEN FUN "fun" NONE 1,TOKEN EOF "eof" NONE 1] (scanTokens "fun"))
    testFor = TestCase (assertEqual "for" [TOKEN FOR "for" NONE 1,TOKEN EOF "eof" NONE 1] (scanTokens "for"))
    testIf = TestCase (assertEqual "if" [TOKEN IF "if" NONE 1,TOKEN EOF "eof" NONE 1] (scanTokens "if"))
    testNil = TestCase (assertEqual "nil" [TOKEN NIL "nil" NIL_LIT 1,TOKEN EOF "eof" NONE 1] (scanTokens "nil"))
    testOr = TestCase (assertEqual "or" [TOKEN OR "or" NONE 1,TOKEN EOF "eof" NONE 1] (scanTokens "or"))
    testPrint = TestCase (assertEqual "print" [TOKEN PRINT "print" NONE 1,TOKEN EOF "eof" NONE 1] (scanTokens "print"))
    testReturn = TestCase (assertEqual "return" [TOKEN RETURN "return" NONE 1,TOKEN EOF "eof" NONE 1] (scanTokens "return"))
    testSuper = TestCase (assertEqual "super" [TOKEN SUPER "super" NONE 1,TOKEN EOF "eof" NONE 1] (scanTokens "super"))
    testThis = TestCase (assertEqual "this" [TOKEN THIS "this" NONE 1,TOKEN EOF "eof" NONE 1] (scanTokens "this"))
    testTrue = TestCase (assertEqual "true" [TOKEN TRUE "true" TRUE_LIT 1,TOKEN EOF "eof" NONE 1] (scanTokens "true"))
    testVar = TestCase (assertEqual "var" [TOKEN VAR "var" NONE 1,TOKEN EOF "eof" NONE 1] (scanTokens "var"))
    testWhile = TestCase (assertEqual "while" [TOKEN WHILE "while" NONE 1,TOKEN EOF "eof" NONE 1] (scanTokens "while"))



    
    -- integration tests.. 
    inputIntegration1 = "space tabs\t\t\tnewlines\n\n\n\n\nend"
    expectedIntegration1 = [TOKEN IDENTIFIER "space" (ID "space") 1, TOKEN IDENTIFIER "tabs" (ID "tabs") 1, TOKEN IDENTIFIER "newlines" (ID "newlines") 1,
                                                                TOKEN IDENTIFIER "end" (ID "end") 6, TOKEN EOF "eof" NONE 6]
    inputIntegration2 = "\"\"\n\"string\" \n"
    expectedIntegration2 = [TOKEN STRING "" (STR "") 1,TOKEN STRING "string" (STR "string") 2, TOKEN EOF "eof" NONE 3]

    inputIntegration3 = "123\n123.456\n.456\n123."
    expectedIntegration3 = [TOKEN NUMBER "123" (NUM 123) 1, TOKEN NUMBER "123.456" (NUM 123.456) 2, TOKEN DOT "." NONE 3, TOKEN NUMBER "456" (NUM 456) 3,
                TOKEN NUMBER "123" (NUM 123) 4, TOKEN DOT "." NONE 4, TOKEN EOF "eof" NONE 4]
    
    inputIntegration4 = "(){};,+-*!===<=>=!=<>/."
    expectedIntegration4 = [TOKEN LEFT_PAREN "(" NONE 1,TOKEN RIGHT_PAREN ")" NONE 1, TOKEN LEFT_BRACE "{" NONE 1, TOKEN RIGHT_BRACE "}" NONE 1,
                            TOKEN SEMICOLON ";" NONE 1, TOKEN COMMA "," NONE 1, TOKEN PLUS "+" NONE 1, TOKEN MINUS "-" NONE 1,
                            TOKEN STAR "*" NONE 1, TOKEN BANG_EQUAL "!=" NONE 1, TOKEN EQUAL_EQUAL "==" NONE 1, TOKEN LESS_EQUAL "<=" NONE 1,
                            TOKEN GREATER_EQUAL ">=" NONE 1, TOKEN BANG_EQUAL "!=" NONE 1, TOKEN LESS "<" NONE 1, TOKEN GREATER ">" NONE 1,
                            TOKEN SLASH "/" NONE 1, TOKEN DOT "." NONE 1, TOKEN EOF "eof" NONE 1]
    inputIntegration5 = "and class else false for fun if nil or return super this true var while"
    expectedIntegration5 = [TOKEN AND "and" NONE 1, TOKEN CLASS "class" NONE 1, TOKEN ELSE "else" NONE 1,TOKEN FALSE "false" FALSE_LIT 1,
                            TOKEN FOR "for" NONE 1, TOKEN FUN "fun" NONE 1, TOKEN IF "if" NONE 1, TOKEN NIL "nil" NIL_LIT 1,
                            TOKEN OR "or" NONE 1, TOKEN RETURN "return" NONE 1, TOKEN SUPER "super" NONE 1,
                            TOKEN THIS "this" NONE 1, TOKEN TRUE "true" TRUE_LIT 1, TOKEN VAR "var" NONE 1, TOKEN WHILE "while" NONE 1,
                            TOKEN EOF "eof" NONE 1]
    inputIntegration6 = "andy formless fo _ _123 _abc ab123\nabcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ1234567890_"
    expectedIntegration6 = [TOKEN IDENTIFIER "andy" (ID "andy") 1,TOKEN IDENTIFIER "formless" (ID "formless") 1,
                            TOKEN IDENTIFIER "fo" (ID "fo") 1,TOKEN IDENTIFIER "_" (ID "_") 1, TOKEN IDENTIFIER "_123" (ID "_123") 1,
                            TOKEN IDENTIFIER "_abc" (ID "_abc") 1, TOKEN IDENTIFIER "ab123" (ID "ab123") 1,
                            TOKEN IDENTIFIER "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ1234567890_" (ID "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ1234567890_") 2,
                            TOKEN EOF "eof" NONE 2]
    
    inputIntegration7 = "//\n//\n//\n"
    expectedIntegration7 = [TOKEN EOF "eof" NONE 4]
    
    inputIntegration8 = "\n\n\n"
    expectedIntegration8 = [TOKEN EOF "eof" NONE 4] -- starting on line number 1

    inputIntegration9 = "\"\n\n\n\""
    expectedIntegration9 = [TOKEN STRING "\n\n\n" (STR "\n\n\n") 4,TOKEN EOF "eof" NONE 4]

    -- 1) whitespace.lox 
    testIntegration1 = TestCase (assertEqual "integration 1" expectedIntegration1 (scanTokens inputIntegration1))
    -- 2) strings.lox 
    testIntegration2 = TestCase (assertEqual "integration 2" expectedIntegration2 (scanTokens inputIntegration2))
    -- 3) numbers.lox 
    testIntegration3 = TestCase (assertEqual "integration3" expectedIntegration3 (scanTokens inputIntegration3))
    -- 4) punktuation.lox 
    testIntegration4 = TestCase (assertEqual "integration4" expectedIntegration4 (scanTokens inputIntegration4))
    -- 5) keywords
    testIntegration5 = TestCase (assertEqual "integration5" expectedIntegration5 (scanTokens inputIntegration5))
    -- 6) identifiers
    testIntegration6 = TestCase (assertEqual "integration6" expectedIntegration6 (scanTokens inputIntegration6))
    -- 7) multiline comment 
    testIntegration7 = TestCase(assertEqual "integration7" expectedIntegration7 (scanTokens inputIntegration7))
    -- 8) correct EOF 
    testIntegration8 = TestCase(assertEqual "integration8" expectedIntegration8 (scanTokens inputIntegration8))

    -- 9) multiline string
    testIntegration9 = TestCase(assertEqual "integration9" expectedIntegration9 (scanTokens inputIntegration9))

    
    testSingleChar = TestList [TestLabel "testDOTToken" testDOT, TestLabel "testLeftParen" testLEFTPAREN,
                      TestLabel "testRightParen" testRIGHTPAREN, TestLabel "testLeftBrace" testLEFTBRACE,
                      TestLabel "testRightBrace" testRIGHTBRACE, TestLabel "testComma" testComma,
                      TestLabel "testMinus" testMinus, TestLabel "testplus" testPlus,
                      TestLabel "testSemicolon" testSemicolon, TestLabel "testStar" testStar,
                      TestLabel "testBang" testBang, TestLabel "testGreater" testGreater,
                      TestLabel "testLess" testLess, TestLabel "testEqual" testEqual, TestLabel "testSlash" testSlash]

    testTwoChar = TestList [TestLabel "testEqualEqual" testEqualEqual, TestLabel "testLessEqual" testLessEqual,
                              TestLabel "testGreaterEqual" testGreaterEqual, TestLabel "testBangEqual" testBangEqual]

    testMisc = TestList [TestLabel "testComment" testComment, TestLabel "testWhitespace" testWhiteSpace,
                         TestLabel "testString" testString, TestLabel "testIdentifier" testIdentifier,
                         TestLabel "testNewline" testNewline, TestLabel "testString2" testString2,
                         TestLabel "testID" testID, TestLabel "testnumbers" testNumbers,
                         TestLabel "test _" testID_]

    testKeywords = TestList [TestLabel "testAnd" testAnd, TestLabel "testClass" testClass,
                             TestLabel "testElse" testElse, TestLabel "testFalse" testFalse,
                             TestLabel "testFun" testFun, TestLabel "testFor" testFor,
                             TestLabel "testIf" testIf, TestLabel "testNil" testNil,
                             TestLabel "testOr" testOr, TestLabel "testPrint" testPrint,
                             TestLabel "testReturn" testReturn, TestLabel "testSuper" testSuper,
                             TestLabel "testThis" testThis, TestLabel "testTrue" testTrue,
                             TestLabel "testVar" testVar, TestLabel "testWhile" testWhile]
    

    test1 = TestList [TestLabel "integration1" testIntegration1, TestLabel "integration2" testIntegration2,
                        TestLabel "integration3" testIntegration3, TestLabel "integration4" testIntegration4,
                        TestLabel "integration5" testIntegration5, TestLabel "integration6" testIntegration6,
                        TestLabel "integration7" testIntegration7, TestLabel "integration8" testIntegration8,
                        TestLabel "integration9" testIntegration9]
