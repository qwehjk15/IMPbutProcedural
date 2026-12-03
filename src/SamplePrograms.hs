module SamplePrograms where

fibPr = "int n := 10; int result := 0; int aux := 1; int newVal := 0; while (NOT (n == 0)) {int newVal := (result + aux); int result := aux; int aux := newVal; int n := n - 1;};"

fibPrWithL = "int n := 10; int fib1 := 0; int fib2 := 1; int newVal := 0; list result := [fib1,fib2]; while (NOT (n == 0)) {int newVal := (fib1 + fib2); int fib1 := fib2; int fib2 := newVal; int n := n - 1; list result := result ++ [newVal];};"
