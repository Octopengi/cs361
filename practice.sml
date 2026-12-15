(** Looking At Values **)
3;
3 + 2;
false;
true;
not(true);
true andalso false;
(** Creating Variables **)
val three = 3;
three;
val five = 3 + 2;
three + five;

(** These are some functions **)

fun double(x: real) = x * 2.0;

double(3.0);

fun min(x, y) =
if (x < y)
then x
else y;

min(1, 15);

(** While SML can determine what types the arguments are, we can explicitly
specify argument types if we wish to do so **)
fun max(x:int, y:int,z:int) =
  if ((x>y) andalso (x>z)) then x
    else (if (y>z) then y else z);

max(3, 2, 2);

fun sum(n) = 
if n = 0
then 0
else n + sum(n-1);

(**
A function that computes the sum of first n numbers, recursively
**)

fun sum(n) = 
if n = 0
then 0
else n + sum(n-1);

sum(10);

(** Heres another recursive function **)
fun factorial(x) = if x=0 then 1
  else x * factorial(x-1);

factorial(5);
factorial(10);

(** Another one: greatest common divisor **)
fun gcd(m,n):int = if m=n then n
  else if m > n then gcd(m-n, n)
    else gcd(m, n-m);

gcd(12, 30); gcd(1, 20); gcd(126, 2357);

(** These are tuples **)
val t1 = (1, 2, 3);
val t2 = (4, (5.0, 6));
val t3 = (7, 8.0, "nine");

fun concat(x, y) =
if x = []
then y
else hd(x)::concat(tl(x), y);

fun length(L) =
if L = nil
then 0
else 1 + length(tl(L));

(* Double all *)
fun doubleall(L) =
if L=[] then []
else (2*hd(L))::doubleall(tl(L));

(* filter even - function keeps only the even numbers found in a list *)
fun filter_even(L) =
  if L = [] then []
  else if hd(L) mod 2 = 0
    then hd(L)::filter_even(tl(L))
   else filter_even(tl(L));

(* sum_list - sums all elements of a list *)
fun sum_list(L) =
if L = [] then 0
else hd(L) + sum_list(tl(L));

fun fact(0) = 1
  | fact(n) = n * fact(n-1);

fun length(nil) = 0
  | length(h::t) = 1 + length(t);

fun concat([], L) = L
  | concat(h::t, L) = h :: concat(t, L);
sum(10);

(** Using 'datatype' we are able to define our own types
This is an example of creating a type for a binary tree **)

(**
A function that computes the sum of first n numbers, recursively
**)

fun sum(n) = 
if n = 0
then 0
else n + sum(n-1);

sum(10);

fun concat(x, y) =
if x = []
then y
else hd(x)::concat(tl(x), y);

(*
val concat = fn : ''a list * ''a list -> ''a list
This one is bitching idk why
*)

fun length(L) =
if L = nil
then 0
else 1 + length(tl(L));

(* Double all *)
fun doubleall(L) =
if L=[] then []
else (2*hd(L))::doubleall(tl(L));

(* filter even - function keeps only the even numbers found in a list *)
fun filter_even(L) =
  if L = [] then []
  else if hd(L) mod 2 = 0
    then hd(L)::filter_even(tl(L))
   else filter_even(tl(L));

(* sum_list - sums all elements of a list *)
fun sum_list(L) =
if L = [] then 0
else hd(L) + sum_list(tl(L));

fun fact(0) = 1
  | fact(n) = n * fact(n-1);

fun length(nil) = 0
  | length(h::t) = 1 + length(t);

fun concat([], L) = L
  | concat(h::t, L) = h :: concat(t, L);