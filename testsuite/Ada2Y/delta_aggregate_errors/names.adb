procedure Names is
   type Kind is (Small, Large);
   type Pair is record A, B : Integer := 0; C : Character := ' '; end record;
   type Variant (K : Kind := Small) is record
      case K is
         when Small => S : Integer := 0;
         when Large => L, M : Integer := 0;
      end case;
   end record;
   type List is array (1 .. 3) of Integer;
   type Matrix is array (1 .. 2, 1 .. 2) of Integer;
   P : Pair;
   V : Variant;
   L : List := (1, 2, 3);
   M : Matrix := (others => (others => 0));
   N : Integer := 0;
begin
   P := (P with delta A | B => 1);
   P := [P with delta A => 1];              --  brackets
   P := (P with delta D => 1);              --  no such component
   P := (P with delta A => 1, A => 2);      --  twice
   P := (P with delta A | C => 1);          --  different types
   P := (P with delta A => 'x');            --  wrong type
   V := (V with delta K => Large);          --  a discriminant
   V := (V with delta S => 1, M => 2);      --  different variants
   V := (V with delta L | M => 2);
   M := (M with delta 1 => (1, 2));         --  two dimensions
   L := (L with delta 'a' => 1);            --  wrong index
   L := (L with delta 1 => 'x');            --  wrong type
   L := (P with delta 1 => 2);              --  wrong base
   N := (N with delta A => 2);              --  not composite
end Names;
