-- unit test module..

module ParserTest where 
    import Tokens
    import Scanner 
    import Parser
    import Test.HUnit    



    testTrue = TestCase (assertEqual "true" "1\nTRUE_LIT;\n" (show $ parseLox "true;"))
    testFive = TestCase (assertEqual "5" "1\n5.0;\n" (show $ parseLox "5;"))
    testFiveTimesTwo = TestCase (assertEqual "5*2;" "1\n(5.0*2.0);\n" (show $ parseLox "5*2;"))
    testTrueAndFalse = TestCase (assertEqual "true and false" "1\n(TRUE_LIT&&FALSE_LIT);\n" (show $ parseLox "true and false;"))
    testMinusTwo = TestCase (assertEqual "-2" "1\n(-2.0);\n" (show $ parseLox "-2;"))
    testEqualEqual = TestCase (assertEqual "(2==3)" "1\n((2.0==3.0));\n" (show $ parseLox "(2==3);"))
    testLargerExpr = TestCase(assertEqual "2+3*5" "1\n(2.0+(3.0*5.0));\n" (show $ parseLox "2+3*5;"))
    testVariable = TestCase (assertEqual "variable22" "1\nvariable22=\"hello\";\n" (show $ parseLox "variable22 = \"hello\";"))
    testFunc = TestCase (assertEqual "func(2)" "1\nfunc(2.0);\n" (show $ parseLox "func(2);"))
    testNestedFunc = TestCase (assertEqual "func(2)(3)" "1\nfunc(2.0)(3.0);\n" (show $ parseLox "func(2)(3);"))
    
    testIfNoelse = TestCase (assertEqual "if(a)5*2;" "1\nif(a)(5.0*2.0);\n" (show $ parseLox "if(a)5*2;"))
    testIfWithElse = TestCase (assertEqual "if(a)5*2;else 99;" "1\nif(a)(5.0*2.0);else99.0;\n" (show $ parseLox "if(a)5*2;else 99;"))
    testBlock = TestCase (assertEqual "{ 5; 7; 9; }" "1\n{5.0;7.0;9.0;}\n" (show $ parseLox "{ 5; 7; 9; }"))
    
    testVarDecl1 = TestCase (assertEqual "var a = 5;" "1\nV DEC -> a=5.0;\n" (show $ parseLox "var a = 5;"))
    testVarDecl2 = TestCase (assertEqual "var c=(2/7);" "1\nV DEC -> c=((2.0/7.0));\n" (show $ parseLox "var c=(2/7);"))
    testVarDecl3 = TestCase (assertEqual "var str     = \"hello\";" "1\nV DEC -> str=\"hello\";\n" (show $ parseLox "var str     = \"hello\";"))
    testVarDecl4 = TestCase (assertEqual "var falseeee  = false;" "1\nV DEC -> falseeee=FALSE_LIT;\n" (show $ parseLox "var falseeee  = false;"))
    testVarDecl5 = TestCase (assertEqual "var empty;  " "1\nV DEC -> empty;\n" (show $ parseLox "var empty;  "))
    testFuncDecl = TestCase (assertEqual "fun func(a,b,c) { 5; return c; }" "1\nF DEC -> func(a,b,c){5.0;return c;}\n" (show $ parseLox "fun func(a,b,c) { 5; return c; }"))
    
    testLargerEx1 = TestCase (assertEqual "if ( a < 5 ) { print g; 88; } else { if (false) { while (a=5) return; }}" "1\nif((a<5.0)){printg;88.0;}else{if(FALSE_LIT){while(a=5.0)return;}}\n" (show $ parseLox "if ( a < 5 ) { print g; 88; } else { if (false) { while (a=5) return; }}"))
    testLargerEx2 = TestCase (assertEqual "true; 5; 5*2;" "3\nTRUE_LIT;\n5.0;\n(5.0*2.0);\n" (show $ parseLox "true; 5; 5*2;"))
    
    testForLoop1 = TestCase (assertEqual "for(var a=1; a < 5; a = a + 1){asdf;print g;}" "1\nfor(V DEC -> a=1.0;(a<5.0);a=(a+1.0)){asdf;printg;}\n" (show $ parseLox "for(var a=1; a < 5; a = a + 1){asdf;print g;}"))
    testForLoop2 = TestCase (assertEqual "for(;;){asdf;print g;}" "1\nfor(;;){asdf;printg;}\n" (show $ parseLox "for(;;){asdf;print g;}"))
    

    test1 = TestList [TestLabel "testTrue" testTrue, TestLabel "testFive" testFive,
                      TestLabel "testFiveTimesTwo" testFiveTimesTwo, TestLabel "testTrueAndFalse" testTrueAndFalse,
                      TestLabel "testMinusTwo" testMinusTwo, TestLabel "testEqualEqual" testEqualEqual,
                      TestLabel "testVariable" testVariable, TestLabel "testLargerExpr" testLargerExpr,
                      TestLabel "testFunc" testFunc, TestLabel "testNestedFunc" testNestedFunc,
                      TestLabel "testIfNoelse" testIfNoelse, TestLabel "testIfWithElse" testIfWithElse,
                      TestLabel "testBlock" testBlock, TestLabel "testVarDecl1" testVarDecl1,
                      TestLabel "testVarDecl2" testVarDecl2, TestLabel "testVarDecl3" testVarDecl3,
                      TestLabel "testVarDecl4" testVarDecl4, TestLabel "testVarDecl5" testVarDecl5,
                      TestLabel "testFuncDecl" testFuncDecl, TestLabel "testLargerEx1" testLargerEx1,
                      TestLabel "testLargerEx2" testLargerEx2, TestLabel "testForLoop1" testForLoop1,
                      TestLabel "testForLoop2" testForLoop2]