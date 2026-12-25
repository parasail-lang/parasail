--  Report, version 0.  See the comment in the specification.

package body Report is

   type Status is (Pass, Fail, Does_Not_Apply, Action_Required);

   Test_Status : Status := Fail;
   Test_Name : Univ_String := "NO_NAME";

   procedure Test (Name : Univ_String; Descr : Univ_String) is
   begin
      Test_Status := Pass;
      Test_Name := Name;
      Println ("");
      Println (",.,. " & Name & " ACATS (Ada202x interpreter)");
      Println ("---- " & Name & " " & Descr & ".");
   end Test;

   procedure Comment (Descr : Univ_String) is
   begin
      Println ("   - " & Test_Name & " " & Descr & ".");
   end Comment;

   procedure Failed (Descr : Univ_String) is
   begin
      Test_Status := Fail;
      Println ("   * " & Test_Name & " " & Descr & ".");
   end Failed;

   procedure Not_Applicable (Descr : Univ_String) is
   begin
      if Test_Status = Pass or else Test_Status = Action_Required then
         Test_Status := Does_Not_Apply;
      end if;
      Println ("   + " & Test_Name & " " & Descr & ".");
   end Not_Applicable;

   procedure Special_Action (Descr : Univ_String) is
   begin
      if Test_Status = Pass then
         Test_Status := Action_Required;
      end if;
      Println ("   ! " & Test_Name & " " & Descr & ".");
   end Special_Action;

   procedure Result is
   begin
      if Test_Status = Pass then
         Println ("==== " & Test_Name &
                  " PASSED ============================.");
      elsif Test_Status = Does_Not_Apply then
         Println ("++++ " & Test_Name &
                  " NOT-APPLICABLE ++++++++++++++++++++.");
      elsif Test_Status = Action_Required then
         Println ("!!!! " & Test_Name &
                  " TENTATIVELY PASSED !!!!!!!!!!!!!!!!.");
         Println ("!!!! SEE '!' COMMENTS FOR SPECIAL NOTES!!");
      else
         Println ("**** " & Test_Name &
                  " FAILED ****************************.");
      end if;
      Test_Status := Fail;
      Test_Name := "NO_NAME";
   end Result;

   function Equal (X, Y : Integer) return Boolean is
      Rec_Limit : constant Integer := 3;
   begin
      if X < 0 then
         if Y < 0 then
            return Equal (-X, -Y);
         else
            return False;
         end if;
      elsif X > Rec_Limit then
         return Equal (Rec_Limit, Y - X + Rec_Limit);
      elsif X > 0 then
         return Equal (X - 1, Y - 1);
      else
         return Y = 0;
      end if;
   end Equal;

   function Ident_Int (X : Integer) return Integer is
   begin
      if Equal (X, X) then
         return X;
      end if;
      return 0;
   end Ident_Int;

   function Ident_Char (X : Univ_Character) return Univ_Character is
   begin
      if X = X then
         return X;
      end if;
      return '0';
   end Ident_Char;

   function Ident_Bool (X : Boolean) return Boolean is
   begin
      if X then
         return True;
      end if;
      return False;
   end Ident_Bool;

   function Ident_Str (X : Univ_String) return Univ_String is
   begin
      if X = X then
         return X;
      end if;
      return "";
   end Ident_Str;

end Report;
