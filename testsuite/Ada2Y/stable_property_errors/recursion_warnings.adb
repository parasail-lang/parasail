--  Only warnings: a stable property function that calls a subprogram whose
--  postcondition calls the property function again, RM 7.3.4 (28/5, 29/5)

procedure Recursion_Warnings is
   package P is
      type Bag is tagged private
        with Stable_Properties => (Is_Empty, Size);
      function Length (B : Bag) return Natural;
      function Length_2 (B : Bag) return Natural with Global => null;
      function Length_3 (B : Bag) return Natural
        with Stable_Properties => (not Is_Empty);
      function Is_Empty (B : Bag) return Boolean is
        (Length (B) = 0);                             --  Warning
      function Size (B : Bag) return Natural;

      type Number is new Integer
        with Stable_Properties => (Is_Zero);
      function Image (N : Number) return String is (N'Image);
      function Is_Zero (N : Number) return Boolean is
        (Image (N) = " 0");                           --  Warning

      type Thing is tagged null record
        with Stable_Properties'Class => (Is_Named);
      function Name (T : Thing) return String is ("");
      function Is_Named (T : Thing'Class) return Boolean is
        (T.Name /= "");                               --  Warning

      type Quiet is tagged null record
        with Stable_Properties => (Is_Named);
      function Name (Q : Quiet) return String is ("")
        with Post => Name'Result = "" or else Is_Named (Q);
      function Is_Named (Q : Quiet) return Boolean is
        (Q.Name /= "");
      --  No warning: this is not due to Stable_Properties
   private
      type Bag is tagged record
         Count : Natural := 0;
      end record;
      function Length (B : Bag) return Natural is (B.Count);
      function Length_2 (B : Bag) return Natural is (B.Count);
      function Length_3 (B : Bag) return Natural is (B.Count);
   end P;

   package body P is
      function Size (B : Bag) return Natural is
      begin
         if B.Count = 0 then
            return Length_2 (B);                      --  No warning
         end if;
         return B.Length_3 + B.Length;                --  Two warnings
      end Size;
   end P;
begin
   null;
end Recursion_Warnings;
