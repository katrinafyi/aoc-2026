conn(R+1,C,up) :- conn(R,C,down).
conn(R-1,C,down) :- conn(R,C,up).

conn(R,C+1,left) :- conn(R,C,right).
conn(R,C-1,right) :- conn(R,C,left).

-conn(R+1,C,up)   :- -conn(R,C,down).
-conn(R-1,C,down) :- -conn(R,C,up).

-conn(R,C+1,left)  :- -conn(R,C,right).
-conn(R,C-1,right) :- -conn(R,C,left).

dir(up; down; left; right).

{ conn(R,C,D) : dir(D) } 2 :- coord(R,C).

conn(R,C,D) :- 2 { -conn(R,C,D2) : dir(D2), D2 != D }, dir(D), coord(R,C).
-conn(R,C,D) :- 2 { conn(R,C,D2) : dir(D2), D2 != D }, dir(D), coord(R,C).

#const rows=150.
#const cols=150.
coord( 0..(rows-1) , 0..(cols-1) ).

-conn(0,   0..(cols-1),up).
-conn(rows-1,0..(cols-1),down).

-conn(0..(rows-1),0,   left).
-conn(0..(rows-1),cols-1,right).

known(R,C) :- 2 { conn(R,C,D) : dir(D)}, coord(R,C).

#show known/2.
