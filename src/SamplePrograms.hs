module SamplePrograms where

fibPr = "int n := 10; int result := 0; int aux := 1; int newVal := 0; while (NOT (n == 0)) {int newVal := (result + aux); int aux := result; int result := newVal; int n := n - 1;};"

fibPrWithL = "int n := 10; int result := 0; int aux := 1; int newVal := 0; list fib := [0,1]; while (NOT (n == 0)) {int newVal := (result + aux); int aux := result; int result := newVal; int n := n - 1; list fib := fib ++ [newVal];};"
