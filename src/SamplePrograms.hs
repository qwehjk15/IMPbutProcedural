module SamplePrograms where

fibProc = "int n := 10; int result := 0; int aux := 1; int newVal := 0; while (NOT (n == 0)) {int newVal := (result + aux); int result := aux; int aux := newVal; int n := n - 1;};"
{-fibPr2 = "int n := 10; list fib := [0,1]; int newVal := 0; while (NOT (n == 0)) {int fst := head(fib); int scnd := head(tail(fib)); list fib := [scnd, (fst + scnd)]; int n := n - 1;}; int result := head(fib);"

fibPrWithL = "int n := 10; int fib1 := 0; int fib2 := 1; int newVal := 0; list result := [fib1,fib2]; while (n >= 2) {int newVal := (fib1 + fib2); int fib1 := fib2; int fib2 := newVal; int n := n - 1; list l := [newVal]; list result := result ++ l;};"

fact = "int n := 10; int result := 1; while (n >= 1) {int result := result * n; int n := n - 1;};"

add = "int n := 1; int m := 2; int result := n + m;"

half = "int n := 15; int result := 0; while (n >= 2) {int n := n - 2; int result := result + 1;};"-}


--inputs are all n
fibP = "list fib := [0,1]; int newVal := 0; while (NOT (n == 0)) {int fst := head(fib); int scnd := head(tail(fib)); list fib := [scnd, (fst + scnd)]; int n := n - 1;}; int result := head(fib);"
fibPWL = "list fib := [0,1]; int newVal := 0; list result := fib; while (n >= 2) {int fst := head(fib); int scnd := head(tail(fib)); list fib := [scnd, (fst + scnd)]; int n := n - 1; list l := tail(fib); list result := result ++ tail(fib);};"
--returns entire list

fact = "int result := 1; while (n >= 1) {int result := result * n; int n := n - 1;};"
--also has input m
add = "int result := n + m;"

half = "int result := 0; while (n >= 2) {int n := n - 2; int result := result + 1;};"
