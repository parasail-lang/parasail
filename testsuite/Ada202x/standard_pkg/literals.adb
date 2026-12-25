--  Literals of user-defined types, derived types, hiding, null arrays,
--  modular attributes, linked records, and slices used as operands

with Report; use Report;
procedure Literals is

   procedure Char_Literals is
      type Grade is ('A', 'B', C, 'D');
      type Marks is array (Positive range <>) of Grade;
      type Name is array (1 .. 3) of Character;
      type Names is array (1 .. 2) of Name;
      type Table is array (1 .. 2, 1 .. 3) of Character;
      G : Grade := 'B';
      M1 : Marks := "ABBD";
      N : Name := "xyz";
      NN : Names := ("abc", "def");
      T : Table := ("abc", "def");
      E : Marks (1 .. 0) := "";
   begin
      Comment (Grade'Image (G) & Grade'Image (M1 (4)) & Integer'Image (M1'Last));
      Comment (N (2) & NN (2) (3) & T (2, 1) & Integer'Image (E'Length));
      N := "qrs";
      if N = "qrs" and N /= "abc" and G /= 'A' and G in 'B' .. 'D' then
         Comment ("ok");
      end if;
      if Grade'Image (C)'First = 1 and Grade'Image (C)'Length = 1 then Comment ("img ok"); end if;
      case G is when 'A' => null; when 'B' => Comment ("case ok"); when others => null; end case;
   end Char_Literals;

   procedure Derived is
      type Enum is (A, BC, 'D');
      type New_Enum is new Enum;
      type Sub_Enum is new Enum range A .. BC;
      type Flag is new Boolean;
      type Whole is new Integer range 0 .. Integer'Last;
      N : New_Enum := BC;
      U : Sub_Enum := A;
      F : Flag := True;
      E : exception;
      S : String (1 .. 2) := ASCII.HT & "x";
      use ASCII;
   begin
      Comment (New_Enum'Image (N) & Sub_Enum'Image (Sub_Enum'Last) & Whole'Image (Whole'Last));
      if N = BC and N in A .. BC and N /= 'D' and F = True and S (1) = HT and DEL > 'a' then
         Comment ("ok");
      end if;
      if 000000000000000000000000000000000000000247 = 247 and 35E0000000000000000000000000000000000000001 = 350 then
         Comment ("zeros ok" & Integer'Image (3) (2) & Integer'Image (016#0F#));
      end if;
      for I in New_Enum loop Comment (New_Enum'Image (I)); end loop;
   end Derived;

   procedure Hiding is
      type Mat is array (Integer range <>, Positive range <>) of Integer;
      subtype M23 is Mat (0 .. 1, 1 .. 3);
      M : M23 := (others => (others => 7));
      N : Mat (2 .. 3, 4 .. 5) := ((1, 2), (3, 4));
      I : Integer := 1;
      S : String (1 .. 3) := "xyz";
   begin
      Comment (Integer'Image (M'First) & Integer'Image (M23'Last (2)) &
        Integer'Image (N'First (2)) & Integer'Image (N (3, 5)));
      for J in N'Range (2) loop I := I + J; end loop;
      Comment (Integer'Image (I));
      declare
         I : Integer := 5;
         S : Boolean := True;
         procedure P (I : String) is
            M : Character := I (I'First);
         begin
            Comment (I & M);
         end P;
      begin
         for I in 1 .. 2 loop
            Comment (Integer'Image (I) & Integer'Image (Hiding.I));
         end loop;
         if S then P (Hiding.S); end if;
      end;
   end Hiding;

   procedure Null_Arrays is
      type Byte is mod 256;
      type Arr is array (Integer range <>) of Integer;
      B : Byte := 255;
      N : Arr (5 .. 1);
      M : Arr (7 .. 9) := (others => 2);
      E : String (4 .. 2) := "";
   begin
      Comment (Byte'Image (Byte'Succ (B)) & Integer'Image (Byte'Pos (B)) & Byte'Image (Byte'Val (7)) & Byte'Image (Byte'Pred (0)));
      Comment (Integer'Image (N'Length) & Integer'Image (N'First) & Integer'Image (N'Last) & Integer'Image (E'First) & Integer'Image (E'Length));
      Comment (Integer'Image (M (8 .. 7)'Length) & Integer'Image (M (7 .. 8)'Length));
   end Null_Arrays;

   procedure Slices is
      type Open is array (Positive range <>) of Integer;
      Q : Open := (3 => 5, 4 => 6, 5 => 7);
      I : Integer := 5;
   begin
      if Q (4 .. 5) (5) = 7 then Comment ("if ok"); end if;
      while Q (3 .. 5) (I) > 5 loop I := I - 1; end loop;
      case Q (3 .. 5) (I) + 1 is
         when 6 => Comment ("case ok");
         when others => Failed ("case");
      end case;
      I := (if Q (4 .. 5) (5) = 6 then 1 else 2);
      Comment (Integer'Image (-Q (4 .. 5) (4)));
   end Slices;

   procedure Linked is
      type Rec;
      type Acc_Rec is access Rec;
      type Rec is record
         A : Integer;
         B : Acc_Rec;
      end record;
      X, Y : Rec := (3, null);
   begin
      if X = Y then Comment ("rec eq ok"); end if;
      Y.A := 4;
      if X /= Y then Comment ("rec ne ok"); end if;
   end Linked;

begin
   Test ("LITERALS", "Try literals and derived types");
   Char_Literals;
   Derived;
   Hiding;
   Null_Arrays;
   Slices;
   Linked;
   Result;
end Literals;
