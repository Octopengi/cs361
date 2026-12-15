3;
(** Standard Arithmetics **)
3+2;

(** Boolean Examples **)
not(true);
true andalso false;

(** Value Bindings **)
val three = 3;
three;
val five = 3+2;
three + five;

(** Functions
SML can imply what the type of the input should be **)
fun double(x) = 2*x;
double(222);

(** Functions with Explicit Type Specifications **)
fun max(x:int, y:int, z:int) =
    if ((x>y) andalso (x>z)) then x
        else (if (y>z) then y else z);
max(3, 2, 1);

(** Recursive Functions **)
fun factorial(x) = if x = 0 then 1
    else x*factorial(x-1);
factorial(5);
factorial(10);

fun gcd(m, n):int = if m=n then n
    else if m>n then gcd(m-n, n)
        else gcd(m, n-m);
gcd(12, 30);
gcd(1, 20);
gcd(126, 2357);
gcd(125, 56345);

(** Tuples **)
val t1 = (1,2,3);
val t2 = (4, (5.0, 6));
val t3 = (7, 8.0, "nine");
(** Length is fixed, elements don't need to match types **)

(** To access an element of a tuple, you use #i
followed by (tuple_identifier)
Indexing starts at 1 instead of 0 **)
#1(t1);
#1(t2);

(** For a nested tuple **)
#2(#2(t2)); (** The second element of the tuple at index 2 **)
#1(#2(t2)); (** The first element of the tuple at index 2 **)

(** Lists **)
[1, 2, 3];
[true, false, true];
[[1,2,3], [4,5], [6]];
(** All elements of a list must be the same type.
[1, [2]]
Is not accepted. At a glance there are only integers, but internally its an integer and an integer list
**)

(** An empty list would be denoted as: 'a **)
[];

(** List Operations **)
hd[1, 2, 3]; (** hd returns the first element of the argument list **)
hd[[1,2], [3]];

tl[1, 2, 3]; (** tl removes the first element of the argument list,
and returns the remaining list **)
tl[[1, 2], [3]];
(** Using either of these on an empty list results in an error **)

(** Lists can be constructed using the binary function :: (cons),
adding the first argument to the front of the second argument **)
5::[];
1::[2,3];
[1, 2]::[[3], [4,5,6,7]];

(** Arguments must match types.
[1]::[2, 3];
Doesn't work because it tries to put an int-list into a list of integers **)

(** Lists can be compared for equality **)
print "EQUALITY OPS--------------------------------";
[1, 2, 3] = [1, 2, 3];
[1, 2] = [2, 1];
tl[1] = [];

(** More Equality Operators **)
[1,2] <> [1,2,3];
[1,2,3] <> [1,2];

(** Concatenation of Lists **)
fun concat(x, y) = if x=[] then y
    else hd(x)::concat(tl(x), y);

concat([1,2], [3,4,5]);
concat([], [1,2]);
concat([1,2], []);
(** There is also the built-in operator @ **)
[6, 7]@[6, 9];

(** More List Processing Functions **)
length[1,2,3];

fun doubleall(L) = if L=[] then []
    else (2*hd(L))::doubleall(tl(L));

doubleall([1,3,5,7]);

(** Function to Reverse a List **)
fun reverse(L) = if L = nil then nil
    else reverse(tl(L)) @ [hd(L)];

reverse([1,2,3]);

(** Function Definition by Patterns **)

fun reverse_p(nil) = nil
|   reverse_p(x::xs) = reverse(xs) @ [x];

reverse_p([1,2,3]);

fun fact_p(0) = 1
| fact_p(n) = n*fact_p(n-1);
fact_p(5);
fact_p(10);

(** This reverse function is able to reverse a list of reals,
while the previous reverse function was unable to **)
fun reverse1(nil) = nil
| reverse1(x::L) = reverse1(L) @ [x];
reverse1([1.0, 2.0,3.0]);

(** Higher Order Functions **)
fun apply(f, L) = if (L=[]) then []
    else f(hd(L))::(apply(f, tl(L)));

fun square(x) = (x:int)*x;
apply(square, [2, 3, 4]);

apply(double, [1, 3, 5, 7]);

(** Curried Functions
    A curried function is a function that has several parameters,
    with no commas or parenthesis in between
**)
fun exp(x, 0) = 1
|   exp(x, y) = x * exp(x, y-1);

fun exp_curried x 0 = 1
| exp_curried x y = x * exp_curried x y-1;

(** Partially Instantiated Functions **)

exp_curried 3;
exp_curried 10;

(** User Defined Data Types **)
datatype Nat = Zero | Suc of Nat;

fun plus n Zero = n
|   plus n (Suc(p)) = Suc(plus n p);
plus (Suc(Zero)) (Suc(Zero));

fun times n Zero = Zero
|   times n (Suc(p)) = plus (times n p) n;
times (Suc(Zero)) (Suc(Zero));

fun natint Zero = 0
|   natint (Suc(n)) = natint(n) + 1;
natint(Suc(Suc(Suc(Zero))));

fun intnat 0 = Zero
|   intnat n = Suc(intnat(n-1));
intnat(3);

(** Binary Tree **)
datatype 'a BinaryTree = btempty |
    bt of 'a * 'a BinaryTree * 'a BinaryTree;

val Tree = bt(2,btempty,
    bt(3,btempty,
        bt(7,bt(6,bt(5,btempty,btempty),
            btempty),
            bt(8,btempty,btempty))
    )
);

(* Binary search tree lookup *)
fun lookup (btempty, x) = false
|   lookup(bt(root:int,left,right),x:int) =
        if (x = root) then true
        else (if (x <= root) then lookup(left,x)
              else lookup(right,x));

lookup(Tree,6);
lookup(Tree,1);
lookup(Tree,9);
lookup(Tree,8);
lookup(btempty,6);

(* Tree traversals *)
fun inorder (btempty) = []
|   inorder(bt(root:'a,left,right)) =
        inorder(left) @ (root :: inorder(right));

fun preorder (btempty) = []
|   preorder(bt(root:'a,left,right)) =
        root :: (preorder(left) @ preorder(right));

fun postorder (btempty) = []
|   postorder(bt(root:'a,left,right)) =
        (postorder(left) @ postorder(right)) @ (root :: []);

(* Expression tree and traversals *)
val Expression =
    bt("+",
        bt("*",
            bt("+",
                bt("2",btempty,btempty),
                bt("5",btempty,btempty)),
            bt("*",
                bt("3",btempty,btempty),
                bt("4",btempty,btempty))),
        bt("*",
            bt("1",btempty,btempty),
            bt("6",btempty,btempty)));

inorder(Expression);
preorder(Expression);
postorder(Expression);

(* Binary tree processing code *)
fun left_subtree btempty = btempty
|   left_subtree(bt(_,left,_)) = left;

fun right_subtree btempty = btempty
|   right_subtree(bt(_,_,right)) = right;

exception LabelHasNilArgument;

fun label btempty = raise LabelHasNilArgument
|   label(bt(value,_,_)) = value;

(* Sample binary trees *)
val Tree = bt(2,btempty,
    bt(3,btempty,
        bt(7,bt(6,bt(5,btempty,btempty),
            btempty),
            bt(8,btempty,btempty))
    )
);

val Tree1 = bt(3,btempty,btempty);

val Tree2 = bt(5,bt(1,btempty,btempty),btempty);

val Tree3 = bt(7,bt(4,btempty,btempty),
    bt(12,btempty,btempty));

val Tree4 = bt("*",
    bt("/",
        bt("-",bt("7",btempty,btempty),
            bt("a",btempty,btempty)),
        bt("5",btempty,btempty)),
    bt("exp",
        bt("+",bt("a",btempty,btempty),
            bt("b",btempty,btempty)),
        bt("3",btempty,btempty)));

val Expression = bt("+",
    bt("*",
        bt("+",
            bt("2",btempty,btempty),
            bt("5",btempty,btempty)),
        bt("*",
            bt("3",btempty,btempty),
            bt("4",btempty,btempty))),
    bt("*",
        bt("1",btempty,btempty),
        bt("6",btempty,btempty)));

lookup(Tree,6);
lookup(Tree,1);
lookup(Tree,8);
lookup(Tree,9);
lookup(btempty,6);
inorder(Tree);
preorder(Tree);
postorder(Tree);
inorder(Expression);
preorder(Expression);
postorder(Expression);
