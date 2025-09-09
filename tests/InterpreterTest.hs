module InterpreterTest where 
    import Tokens
    import Scanner 
    import Parser
    import Interpreter
    import Test.HUnit 


    ------------------------------------------- test basic prints:
    testPrintNil = TestCase (assertEqual "nil test" "nil\n" (Interpreter.test "print nil;"))
    testPrintTrue = TestCase (assertEqual "true test" "true\n" (Interpreter.test "print true;"))
    testPrintFalse = TestCase (assertEqual "false test" "false\n" (Interpreter.test "print false;"))
    testPrintInt = TestCase (assertEqual "integer test" "3\n" (Interpreter.test "print 3;"))
    testPrintFloat = TestCase (assertEqual "float test" "5.7\n" (Interpreter.test "print 5.7;"))
    testPrintString = TestCase (assertEqual "string test" "hello\n" (Interpreter.test "print \"hello\";"))
    
    ------------------------------------------- test logical expressions:
    -- testLogicalAnd
    andShouldPrintFirst = TestCase (assertEqual "shouldPrintFirst" "nil\n" (Interpreter.test "print nil and true;"))
    andShouldPrintFirst2 = TestCase (assertEqual "shouldPrintFirst" "false\n" (Interpreter.test "print (2==3) and true;"))
    andShouldPrintSecond = TestCase (assertEqual "shouldPrintSecond" "hi\n" (Interpreter.test "print true and \"hi\";"))
    andShouldPrintSecond2 = TestCase (assertEqual "shouldPrintSecond" "true\n" (Interpreter.test "print \"hi\" and (\"yes\"==\"yes\");"))
    
    -- testLogicalOr
    orShouldPrintFirst = TestCase (assertEqual "shouldPrintFirst" "hi\n" (Interpreter.test "print \"hi\" or 2;"))
    orShouldPrintSecond = TestCase (assertEqual "shouldPrintFirst" "yes\n" (Interpreter.test "print  nil or \"yes\";"))
    orShouldPrintSecond2 = TestCase (assertEqual "shouldPrintFirst" "true\n" (Interpreter.test "print  nil or (\"yes\"==\"yes\");"))
    
    
    ------------------------------------------- test Misc Binary and Unary expressions

    --negation
    shouldNegateThree = TestCase (assertEqual "negate 1" "-3\n" (Interpreter.test "print -(3);"))
    shouldNotNegateThree = TestCase (assertEqual "negate 2" "3\n" (Interpreter.test "print --(3);"))
    shouldNegateThree2 = TestCase (assertEqual "negate 3" "-3\n" (Interpreter.test "print ---(3);"))
    
    -- ! expressions
    unaryNotShouldPrintFalse = TestCase (assertEqual "!true" "false\n" (Interpreter.test "print !true;"))
    unaryNotShouldPrintTrue = TestCase (assertEqual "!false" "true\n" (Interpreter.test "print !false;"))
    unaryDoubleNotShouldprintTrue = TestCase (assertEqual "!!true" "true\n" (Interpreter.test "print !!true;"))
    unaryDoubleNotShouldprintFalse = TestCase (assertEqual "!!false" "false\n" (Interpreter.test "print !!false;"))
    unaryNotIntShouldPrintFalse = TestCase (assertEqual "!123" "false\n" (Interpreter.test "print !123;"))
    unaryNotZeroShouldPrintFalse = TestCase (assertEqual "!0" "false\n" (Interpreter.test "print !0;"))
    unaryNotNilShouldPrintTrue = TestCase (assertEqual "!nil" "true\n" (Interpreter.test "print !nil;"))
    unaryNotStringShouldPrintFalse = TestCase (assertEqual "!\"\"" "false\n" (Interpreter.test "print !\"\";"))    
    
    -- add
    addShouldReturnInt = TestCase (assertEqual "123+456" "579\n" (Interpreter.test "print 123+456;"))
    addShouldReturnString = TestCase (assertEqual "str+ing" "string\n" (Interpreter.test "print \"str\"+\"ing\";"))
    
    -- subtracting
    subtractShouldReturnInt = TestCase (assertEqual "4-3" "1\n" (Interpreter.test "print 4-3;"))
    subtractShouldReturnFloat = TestCase (assertEqual "1.2 - 1.2" "0\n" (Interpreter.test "print 1.2-1.2;"))
    subtractShouldReturnNegative = TestCase (assertEqual "-1-0" "-1\n" (Interpreter.test "print -(1)-0;"))
    
    -- multiplication
    multShouldExpectInt = TestCase (assertEqual "5*3" "15\n" (Interpreter.test "print 5*3;"))
    multShouldExpectFloat = TestCase (assertEqual "print 12.34 * 0.3;" "3.7020001\n" (Interpreter.test "print 12.34 * 0.3;"))
    
    -- less than
    oneLessThanTwo = TestCase (assertEqual "1<2" "true\n" (Interpreter.test "print 1<2;"))
    twoLessThanTwo = TestCase (assertEqual "2<2" "false\n" (Interpreter.test "print 2<2;"))
    twoLessThanOne = TestCase (assertEqual "2<1" "false\n" (Interpreter.test "print 2<1;"))
    
    -- greater than
    oneGreaterThanTwo = TestCase (assertEqual "1>2" "false\n" (Interpreter.test "print 1>2;"))
    twoGreaterThanTwo = TestCase (assertEqual "2>2" "false\n" (Interpreter.test "print 2>2;"))
    twoGreaterThanOne = TestCase (assertEqual "2>1" "true\n" (Interpreter.test "print 2>1;"))
    
    -- less equal
    oneLETwo = TestCase (assertEqual "1 <= 2" "true\n" (Interpreter.test "print 1 <= 2;"))
    twoLETwo = TestCase (assertEqual "2<=2" "true\n" (Interpreter.test "print 2 <= 2;"))
    twoLEOne = TestCase (assertEqual "2<=1" "false\n" (Interpreter.test "print 2 <= 1;"))
    
    -- greater equal
    oneGETwo = TestCase (assertEqual "1 >= 2;" "false\n" (Interpreter.test "print 1 >= 2;"))
    twoGETwo = TestCase (assertEqual "2 >= 2;" "true\n" (Interpreter.test "print 2 >= 2;"))
    twoGEOne = TestCase (assertEqual "2 >= 1;" "true\n" (Interpreter.test "print 2 >= 1;"))
    
    -- test that zero and negative zero compare the same.
    zeroLessThanMinuszero = TestCase (assertEqual "0<-0" "false\n" (Interpreter.test "print 0 < -0;"))
    minusZeroLessThanZero = TestCase (assertEqual "-0<0" "false\n" (Interpreter.test "print -0 < 0;"))
    minusZeroEqualZero = TestCase (assertEqual "-0==0" "true\n" (Interpreter.test "print 0 == -0;"))

    -- divide
    eightDivTwo = TestCase (assertEqual "8/2" "4\n" (Interpreter.test "print 8/2;"))
    floatDivide = TestCase (assertEqual "12.34 / 12.34;" "1\n" (Interpreter.test "print 12.34 / 12.34;"))

    -- ==
    nilEqnil = TestCase (assertEqual "print nil == nil;" "true\n" (Interpreter.test "print nil == nil;"))
    trueEqTrue = TestCase (assertEqual "print true == true; // expect: true" "true\n" (Interpreter.test "print true == true; // expect: true"))
    falseEqFalse = TestCase (assertEqual "print true == false; // expect: false" "false\n" (Interpreter.test "print true == false; // expect: false"))
    oneEqOne = TestCase (assertEqual "print 1 == 1; // expect: true" "true\n" (Interpreter.test "print 1 == 1; // expect: true"))
    oneEqTwo = TestCase (assertEqual "print 1 == 2; // expect: false" "false\n" (Interpreter.test "print 1 == 2; // expect: false"))
    testShouldBeEqStr = TestCase (assertEqual "print str == str; // expect: true" "true\n" (Interpreter.test "print \"str\" == \"str\"; // expect: true"))
    testShouldNotBeEqStr = TestCase (assertEqual "str == ing expect: false" "false\n" (Interpreter.test "print \"str\" == \"ing\"; // expect: false"))
    nilEqFalse = TestCase (assertEqual "print nil == false; // expect: false" "false\n" (Interpreter.test "print nil == false; // expect: false"))
    falseEqZero = TestCase (assertEqual "print false == 0; // expect: false" "false\n" (Interpreter.test "print false == 0; // expect: false"))
    zeroEqZero = TestCase (assertEqual "print 0 == \"0\"; // expect: false" "false\n" (Interpreter.test "print 0 == \"0\"; // expect: false"))
    
    -- !=
    nilIsNotnil = TestCase (assertEqual "print nil != nil; // expect: false" "false\n" (Interpreter.test "print nil != nil; // expect: false"))
    trueIsNotTrue = TestCase (assertEqual "print true != true; // expect: false" "false\n" (Interpreter.test "print true != true; // expect: false"))
    trueIsNotFalse = TestCase (assertEqual "print true != false; // expect: true" "true\n" (Interpreter.test "print true != false; // expect: true"))
    oneNeqOne = TestCase (assertEqual "print 1 != 1; // expect: false" "false\n" (Interpreter.test "print 1 != 1; // expect: false"))
    oneNeqTwo = TestCase (assertEqual "print 1 != 2; // expect: true" "true\n" (Interpreter.test "print 1 != 2; // expect: true"))
    strNeqstr = TestCase (assertEqual "print \"str\" != \"str\"; // expect: false" "false\n" (Interpreter.test "print \"str\" != \"str\"; // expect: false"))
    strNeqIng = TestCase (assertEqual "print \"str\" != \"ing\"; // expect: true" "true\n" (Interpreter.test "print \"str\" != \"ing\"; // expect: true"))
    nilNeqFalse = TestCase (assertEqual "print nil != false; // expect: true" "true\n" (Interpreter.test "print nil != false; // expect: true"))
    falseNeqZero = TestCase (assertEqual "print false != 0; // expect: true" "true\n" (Interpreter.test "print false != 0; // expect: true"))
    zeroNeqZeroString = TestCase (assertEqual "print 0 != \"0\"; // expect: true" "true\n" (Interpreter.test "print 0 != \"0\"; // expect: true"))

    
    ------------------------------------------- Variables, if cases and blocks
    shouldPrintVariable = TestCase (assertEqual "expect value" "value\n" (Interpreter.test "var a = \"value\"; var a=a; print a;"))
    shouldPrintOk = TestCase (assertEqual "expect ok" "ok\n" (Interpreter.test "if(false){print notDefined;}print \"ok\";"))
    undefinedVariableShouldBeNil = TestCase (assertEqual "expect nil" "nil\n" (Interpreter.test "var a; print a;"))
    shouldPrintShadowLocal = 
        TestCase (assertEqual "expect: shadow local" "shadow\nlocal\n" (Interpreter.test "{var a=\"local\";{var a= \"shadow\"; print a;}print a; }"))
    shouldPrintOuter = TestCase (assertEqual "expect outer" "outer\n" (Interpreter.test "{var a=\"outer\"; {print a;} }"))
    
    -- testWhileLoop
    shouldIterateWhileLoop = TestCase (assertEqual "expect 1 2 3" "1\n2\n3\n" (Interpreter.test "var c = 0; while (c < 3) print c = c + 1;"))
    nestedWhileLoop = TestCase (assertEqual "" "1\n1\n2\n3\n2\n1\n2\n3\n3\n1\n2\n3\n" 
                                (Interpreter.test "var c = 0; while (c < 3) {print c = c + 1;var a=0; while(a<3){print a=a+1;}}"))
    
  

    basicTest = TestList [TestLabel "nil" testPrintNil, TestLabel "true" testPrintTrue, TestLabel "false test" testPrintFalse,
                        TestLabel "int" testPrintInt, TestLabel "float" testPrintFloat,TestLabel "string" testPrintString]

    logicals = TestList [TestLabel "and 1" andShouldPrintFirst, TestLabel "and 2" andShouldPrintSecond,
                        TestLabel "or 1" orShouldPrintFirst, TestLabel "or 2" orShouldPrintSecond,
                        TestLabel "or 3" orShouldPrintSecond2, TestLabel "and 3" andShouldPrintSecond2,
                        TestLabel "and 4"andShouldPrintFirst2]

    binaryAndUnary = TestList [TestLabel "" shouldNegateThree ,TestLabel "" shouldNegateThree2, TestLabel "" shouldNotNegateThree,
                                TestLabel "" unaryNotShouldPrintFalse,TestLabel ""  unaryNotShouldPrintTrue,TestLabel ""  unaryDoubleNotShouldprintTrue,
                                TestLabel "" unaryDoubleNotShouldprintFalse, TestLabel "" unaryNotNilShouldPrintTrue,
                                TestLabel "" unaryNotZeroShouldPrintFalse, TestLabel "" unaryNotIntShouldPrintFalse,
                                TestLabel "" unaryNotStringShouldPrintFalse, TestLabel "" addShouldReturnInt,
                                TestLabel "" addShouldReturnString, TestLabel "" subtractShouldReturnInt,
                                TestLabel "" subtractShouldReturnFloat, TestLabel "" subtractShouldReturnNegative,
                                TestLabel "" multShouldExpectInt, TestLabel "" multShouldExpectFloat,
                                TestLabel "" oneLessThanTwo, TestLabel "" twoLessThanTwo, TestLabel "" twoLessThanOne,
                                TestLabel "" oneGreaterThanTwo,TestLabel "" twoGreaterThanTwo,TestLabel "" twoGreaterThanOne,
                                TestLabel "" oneLETwo, TestLabel "" twoLETwo, TestLabel "" twoLEOne,
                                TestLabel "" oneGETwo, TestLabel "" twoGETwo, TestLabel "" twoGEOne,
                                TestLabel "" zeroLessThanMinuszero,TestLabel "" minusZeroLessThanZero,TestLabel "" minusZeroEqualZero,
                                TestLabel "" eightDivTwo, TestLabel "" floatDivide, TestLabel "" nilEqnil,
                                TestLabel "" trueEqTrue, TestLabel "" falseEqFalse, TestLabel "" oneEqOne, TestLabel "" oneEqTwo,
                                TestLabel "" testShouldBeEqStr,TestLabel "" testShouldNotBeEqStr,
                                TestLabel "" nilEqFalse, TestLabel "" falseEqZero, TestLabel "" zeroEqZero,
                                TestLabel "" nilIsNotnil, TestLabel "" trueIsNotTrue, TestLabel "" trueIsNotFalse,
                                TestLabel "" oneNeqOne, TestLabel "" oneNeqTwo, TestLabel "" strNeqstr, 
                                TestLabel "" strNeqIng, TestLabel "" nilNeqFalse, TestLabel "" falseNeqZero,
                                TestLabel "" zeroNeqZeroString] 

    misc = TestList [TestLabel "" shouldPrintVariable, TestLabel "" shouldPrintOk, TestLabel "" undefinedVariableShouldBeNil,
                    TestLabel "" shouldPrintShadowLocal, TestLabel "" shouldPrintOuter, TestLabel "" shouldIterateWhileLoop,
                    TestLabel "" nestedWhileLoop] 

    all' =  TestList $ [basicTest] ++ [logicals]++[binaryAndUnary]++[misc]-- ++[logicals]++[binaryAndUnary]++[misc]