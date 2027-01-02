--  Mistakes with the aspect Constrained
procedure Aspect_Mistakes is
   function Yes return Boolean is (True);

   subtype Fixed is String (1 .. 3);
   type Sized (Length : Natural := 0) is record
      Text : String (1 .. Length);
   end record;

   A : String := "a" with Constrained => Yes;       --  ERROR: not static
   B : String with Constrained => True;             --  ERROR: no initial value
   C : Fixed := "abc" with Constrained => False;    --  ERROR: constrained
   D : Integer := 1 with Constrained => False;      --  ERROR: elementary
   subtype E is Fixed with Constrained => False;    --  ERROR: constrained
   subtype F is Integer with Constrained => True;   --  ERROR: elementary

   type Reader is access constant String
     with Constrained => False;                     --  ERROR: constant
   type To_Fixed is access all Fixed
     with Constrained => False;                     --  ERROR: constrained
   type To_Integer is access all Integer
     with Constrained => True;                      --  ERROR: elementary
   type Free is access all String with Constrained => False;
   type Child is new Free with Constrained => False;    --  ERROR: derived
   subtype Sub is Free with Constrained => False;       --  ERROR: subtype
   subtype Three is Free (1 .. 3);                      --  ERROR: constraint
   type Plain is access all String;
   subtype Plain_3 is Plain (1 .. 3);
   type Free_Sized is access all Sized with Constrained => False;
   type Kept_Sized is access all Sized with Constrained => True;
   type Any_Sized  is access all Sized;
   type Viewer     is access constant String;

   X  : aliased String;
   Y  : aliased Fixed := "abc";
   V  : aliased Sized;
   W  : aliased Sized (2);

   P1 : Free  := X'Access;
   P2 : Free  := Y'Access;                          --  ERROR: constrained
   P3 : Plain := X'Access;                          --  ERROR: not constrained
   P4 : Viewer := X'Access;                         --  ERROR: not constrained
   P5 : Free_Sized := V'Access;
   P6 : Free_Sized := W'Access;                     --  ERROR: constrained
   P7 : Kept_Sized := V'Access;                     --  ERROR: not constrained
   P8 : Kept_Sized := W'Access;
   P9 : Any_Sized  := V'Access;
   Q9 : Any_Sized  := W'Access;
begin
   null;
end Aspect_Mistakes;
