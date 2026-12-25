--  See the comment in the specification.

package body Report is

   type Status is (Pass, Fail, Does_Not_Apply, Action_Required);

   No_Name : constant String := "NO_NAME";
   Test_Status : Status := Fail;
   Test_Name : String (1 .. 20) := (others => ' ');
   Test_Name_Len : Natural := 0;

   --  TBD: Use Ada.Text_IO, once it exists.
   procedure Put_Line (Item : String) is
   begin
      A2X.Core.Univ_String.Println (Standard."to_univ" (Item));
   end Put_Line;

   function Current_Name return String is
   begin
      if Test_Name_Len = 0 then
         return No_Name;
      end if;
      return Test_Name (1 .. Test_Name_Len);
   end Current_Name;

   procedure Test (Name : String; Descr : String) is
   begin
      Test_Status := Pass;
      Test_Name_Len := Name'Length;
      if Test_Name_Len > Test_Name'Length then
         Test_Name_Len := Test_Name'Length;
      end if;
      Test_Name (1 .. Test_Name_Len) :=
        Name (Name'First .. Name'First + Test_Name_Len - 1);
      Put_Line ("");
      Put_Line (",.,. " & Name & " ACATS (Ada202x interpreter)");
      Put_Line ("---- " & Name & " " & Descr & ".");
   end Test;

   procedure Comment (Descr : String) is
   begin
      Put_Line ("   - " & Current_Name & " " & Descr & ".");
   end Comment;

   procedure Failed (Descr : String) is
   begin
      Test_Status := Fail;
      Put_Line ("   * " & Current_Name & " " & Descr & ".");
   end Failed;

   procedure Not_Applicable (Descr : String) is
   begin
      if Test_Status = Pass or else Test_Status = Action_Required then
         Test_Status := Does_Not_Apply;
      end if;
      Put_Line ("   + " & Current_Name & " " & Descr & ".");
   end Not_Applicable;

   procedure Special_Action (Descr : String) is
   begin
      if Test_Status = Pass then
         Test_Status := Action_Required;
      end if;
      Put_Line ("   ! " & Current_Name & " " & Descr & ".");
   end Special_Action;

   procedure Result is
   begin
      if Test_Status = Pass then
         Put_Line ("==== " & Current_Name &
                  " PASSED ============================.");
      elsif Test_Status = Does_Not_Apply then
         Put_Line ("++++ " & Current_Name &
                  " NOT-APPLICABLE ++++++++++++++++++++.");
      elsif Test_Status = Action_Required then
         Put_Line ("!!!! " & Current_Name &
                  " TENTATIVELY PASSED !!!!!!!!!!!!!!!!.");
         Put_Line ("!!!! SEE '!' COMMENTS FOR SPECIAL NOTES!!");
      else
         Put_Line ("**** " & Current_Name &
                  " FAILED ****************************.");
      end if;
      Test_Status := Fail;
      Test_Name_Len := 0;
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

   function Ident_Char (X : Character) return Character is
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

   function Ident_Wide_Char (X : Wide_Character) return Wide_Character is
   begin
      if X = X then
         return X;
      end if;
      return '0';
   end Ident_Wide_Char;

   function Ident_Str (X : String) return String is
   begin
      if X = X then
         return X;
      end if;
      return "";
   end Ident_Str;

   function Ident_Wide_Str (X : Wide_String) return Wide_String is
   begin
      if X = X then
         return X;
      end if;
      return "";
   end Ident_Wide_Str;

   function Legal_File_Name (X : File_Num := 1; Nam : String := "")
     return String
   is
      Suffix : String (2 .. 6);
   begin
      if Nam = "" then
         Suffix := Test_Name (3 .. 7);
      else
         Suffix := Nam (3 .. 7);
      end if;

      case X is
         when 1 => return 'X' & Suffix;
         when 2 => return 'Y' & Suffix;
         when 3 => return 'Z' & Suffix;
         when 4 => return 'V' & Suffix;
         when 5 => return 'W' & Suffix;
      end case;
   end Legal_File_Name;

   function Time_Stamp return String is
   begin
      --  TBD: Use Ada.Calendar, once it exists.
      return "TIME NOT AVAILABLE";
   end Time_Stamp;

end Report;
