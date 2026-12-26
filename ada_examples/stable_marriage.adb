--  The Gale-Shapley algorithm for the stable marriage problem

with Ada.Text_IO; use Ada.Text_IO;
procedure Stable_Marriage is

   type Man is (Abe, Bob, Col, Dan);
   type Woman is (Abi, Bea, Cath, Dee);

   type Rank is range 1 .. 4;
   type Mens_Choices is array (Man, Rank) of Woman;
   type Womens_Choices is array (Woman, Rank) of Man;

   Mens_List : constant Mens_Choices :=
     (Abe => (Abi, Bea, Cath, Dee),
      Bob => (Bea, Abi, Dee, Cath),
      Col => (Abi, Dee, Bea, Cath),
      Dan => (Bea, Cath, Abi, Dee));
   Womens_List : constant Womens_Choices :=
     (Abi  => (Bob, Col, Abe, Dan),
      Bea  => (Abe, Dan, Bob, Col),
      Cath => (Abe, Bob, Col, Dan),
      Dee  => (Dan, Abe, Col, Bob));

   type Engagement (Is_Engaged : Boolean := False) is record
      case Is_Engaged is
         when True => Fiance : Man;
         when False => null;
      end case;
   end record;

   function Rank_Of (W : Woman; M : Man) return Rank is
   begin
      for R in Rank loop
         if Womens_List (W, R) = M then
            return R;
         end if;
      end loop;
      raise Program_Error;
   end Rank_Of;

   Engaged : array (Woman) of Engagement;
   Is_Free : array (Man) of Boolean := (others => True);
   Asked   : array (Man) of Natural := (others => 0);
begin
   while (for some M in Man => Is_Free (M)) loop
      for M in Man loop
         if Is_Free (M) then
            Asked (M) := Asked (M) + 1;
            declare
               W : constant Woman := Mens_List (M, Rank (Asked (M)));
               E : Engagement renames Engaged (W);
            begin
               Put_Line (M'Image & " asks " & W'Image);
               if not E.Is_Engaged then
                  E := (True, M);
                  Is_Free (M) := False;
               elsif Rank_Of (W, M) < Rank_Of (W, E.Fiance) then
                  Put_Line ("  who leaves " & E.Fiance'Image);
                  Is_Free (E.Fiance) := True;
                  E := (True, M);
                  Is_Free (M) := False;
               end if;
            end;
         end if;
      end loop;
   end loop;

   for W in Woman loop
      Put_Line (W'Image & " marries " & Engaged (W).Fiance'Image);
   end loop;
end Stable_Marriage;
