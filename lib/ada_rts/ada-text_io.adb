with Host_IO;
package body Ada.Text_IO is

   package Host renames Host_IO;

   In_Number  : constant := 1;
   Out_Number : constant := 2;
   Err_Number : constant := 3;
   --  The numbers of the standard files

   function Univ (S : String) return Host.Univ_String is
     (Standard."to_univ" (S));

   procedure Do_It (File : File_Type; Op : Integer; Arg : Integer := 0) is
   begin
      Host.Check (Host.File_Operation (File.Number, Op, Arg));
   end Do_It;

   function Query (File : File_Type; Op : Integer; Arg : Integer := 0)
     return Integer is
      Result : constant Integer :=
        Host.File_Operation (File.Number, Op, Arg);
   begin
      Host.Check (Result);
      return Result;
   end Query;

   --  File Management

   procedure Open_Or_Create
     (File : in out File_Type; Create : Integer; Mode : File_Mode;
      Name, Form : String) is
      Number : Integer;
   begin
      if Is_Open (File) then
         raise Status_Error;
      end if;
      Number := Host.Open_File
        (Create, File_Mode'Pos (Mode), Univ (Name), Univ (Form));
      Host.Check (Number);
      File.Number := Number;
   end Open_Or_Create;

   procedure Create
     (File : in out File_Type;
      Mode : in File_Mode := Out_File;
      Name : in String := "";
      Form : in String := "") is
   begin
      Open_Or_Create (File, 1, Mode, Name, Form);
   end Create;

   procedure Open
     (File : in out File_Type;
      Mode : in File_Mode;
      Name : in String;
      Form : in String := "") is
   begin
      Open_Or_Create (File, 0, Mode, Name, Form);
   end Open;

   procedure Close (File : in out File_Type) is
   begin
      Do_It (File, Host.Op_Close);
      File.Number := 0;
   end Close;

   procedure Delete (File : in out File_Type) is
   begin
      Do_It (File, Host.Op_Delete);
      File.Number := 0;
   end Delete;

   procedure Reset (File : in out File_Type; Mode : in File_Mode) is
   begin
      Do_It (File, Host.Op_Reset, File_Mode'Pos (Mode));
   end Reset;

   procedure Reset (File : in out File_Type) is
   begin
      Do_It (File, Host.Op_Reset, -1);
   end Reset;

   function Mode (File : in File_Type) return File_Mode is
     (File_Mode'Val (Query (File, Host.Op_Mode)));

   function Name (File : in File_Type) return String is
     (Host.Text_Of (Host.Get_Text (File.Number, Host.Get_Name, 0, 0)));

   function Form (File : in File_Type) return String is
     (Host.Text_Of (Host.Get_Text (File.Number, Host.Get_Form, 0, 0)));

   function Is_Open (File : in File_Type) return Boolean is
     (File.Number /= 0 and then Query (File, Host.Op_Is_Open) = 1);

   --  Control of default input, output and error files

   procedure Set_Input (File : in File_Type) is
   begin
      Do_It (File, Host.Op_Set_Input);
   end Set_Input;

   procedure Set_Output (File : in File_Type) is
   begin
      Do_It (File, Host.Op_Set_Output);
   end Set_Output;

   procedure Set_Error (File : in File_Type) is
   begin
      Do_It (File, Host.Op_Set_Error);
   end Set_Error;

   function Standard_Input return File_Type is ((Number => In_Number));
   function Standard_Output return File_Type is ((Number => Out_Number));
   function Standard_Error return File_Type is ((Number => Err_Number));

   function Current_Input return File_Type is
     ((Number => Host.File_Operation (0, Host.Op_Current_Input, 0)));
   function Current_Output return File_Type is
     ((Number => Host.File_Operation (0, Host.Op_Current_Output, 0)));
   function Current_Error return File_Type is
     ((Number => Host.File_Operation (0, Host.Op_Current_Error, 0)));

   --  Buffer control

   procedure Flush (File : in File_Type) is
   begin
      Do_It (File, Host.Op_Flush);
   end Flush;

   procedure Flush is
   begin
      Flush (Current_Output);
   end Flush;

   --  Specification of line and page lengths

   procedure Set_Line_Length (File : in File_Type; To : in Count) is
   begin
      Do_It (File, Host.Op_Set_Line_Length, Integer (To));
   end Set_Line_Length;

   procedure Set_Line_Length (To : in Count) is
   begin
      Set_Line_Length (Current_Output, To);
   end Set_Line_Length;

   procedure Set_Page_Length (File : in File_Type; To : in Count) is
   begin
      Do_It (File, Host.Op_Set_Page_Length, Integer (To));
   end Set_Page_Length;

   procedure Set_Page_Length (To : in Count) is
   begin
      Set_Page_Length (Current_Output, To);
   end Set_Page_Length;

   function Line_Length (File : in File_Type) return Count is
     (Count (Query (File, Host.Op_Line_Length)));

   function Line_Length return Count is (Line_Length (Current_Output));

   function Page_Length (File : in File_Type) return Count is
     (Count (Query (File, Host.Op_Page_Length)));

   function Page_Length return Count is (Page_Length (Current_Output));

   --  Column, Line, and Page Control

   procedure New_Line (File : in File_Type; Spacing : in Positive_Count := 1)
   is
   begin
      Do_It (File, Host.Op_New_Line, Integer (Spacing));
   end New_Line;

   procedure New_Line (Spacing : in Positive_Count := 1)
   is
   begin
      New_Line (Current_Output, Spacing);
   end New_Line;

   procedure Skip_Line (File : in File_Type; Spacing : in Positive_Count := 1)
   is
   begin
      Do_It (File, Host.Op_Skip_Line, Integer (Spacing));
   end Skip_Line;

   procedure Skip_Line (Spacing : in Positive_Count := 1)
   is
   begin
      Skip_Line (Current_Input, Spacing);
   end Skip_Line;

   function End_Of_Line (File : in File_Type) return Boolean is
     (Query (File, Host.Op_End_Of_Line) = 1);

   function End_Of_Line return Boolean is (End_Of_Line (Current_Input));

   procedure New_Page (File : in File_Type) is
   begin
      Do_It (File, Host.Op_New_Page);
   end New_Page;

   procedure New_Page is
   begin
      New_Page (Current_Output);
   end New_Page;

   procedure Skip_Page (File : in File_Type) is
   begin
      Do_It (File, Host.Op_Skip_Page);
   end Skip_Page;

   procedure Skip_Page is
   begin
      Skip_Page (Current_Input);
   end Skip_Page;

   function End_Of_Page (File : in File_Type) return Boolean is
     (Query (File, Host.Op_End_Of_Page) = 1);

   function End_Of_Page return Boolean is (End_Of_Page (Current_Input));

   function End_Of_File (File : in File_Type) return Boolean is
     (Query (File, Host.Op_End_Of_File) = 1);

   function End_Of_File return Boolean is (End_Of_File (Current_Input));

   procedure Set_Col (File : in File_Type; To : in Positive_Count) is
   begin
      Do_It (File, Host.Op_Set_Col, Integer (To));
   end Set_Col;

   procedure Set_Col (To : in Positive_Count) is
   begin
      Set_Col (Current_Output, To);
   end Set_Col;

   procedure Set_Line (File : in File_Type; To : in Positive_Count) is
   begin
      Do_It (File, Host.Op_Set_Line, Integer (To));
   end Set_Line;

   procedure Set_Line (To : in Positive_Count) is
   begin
      Set_Line (Current_Output, To);
   end Set_Line;

   function Col (File : in File_Type) return Positive_Count is
     (Positive_Count (Query (File, Host.Op_Col)));

   function Col return Positive_Count is (Col (Current_Output));

   function Line (File : in File_Type) return Positive_Count is
     (Positive_Count (Query (File, Host.Op_Line)));

   function Line return Positive_Count is (Line (Current_Output));

   function Page (File : in File_Type) return Positive_Count is
     (Positive_Count (Query (File, Host.Op_Page)));

   function Page return Positive_Count is (Page (Current_Output));

   --  Character Input-Output

   procedure Get (File : in File_Type; Item : out Character) is
   begin
      Item := Character'Val (Query (File, Host.Op_Get));
   end Get;

   procedure Get (Item : out Character) is
   begin
      Get (Current_Input, Item);
   end Get;

   procedure Put (File : in File_Type; Item : in Character) is
      S : String (1 .. 1);
   begin
      S (1) := Item;
      Put (File, S);
   end Put;

   procedure Put (Item : in Character) is
   begin
      Put (Current_Output, Item);
   end Put;

   procedure Look_Ahead
     (File : in File_Type; Item : out Character; End_Of_Line : out Boolean) is
      Code : constant Integer := Query (File, Host.Op_Look_Ahead);
   begin
      End_Of_Line := Code = Host.End_Of_Line_Code;
      Item := (if End_Of_Line then ' ' else Character'Val (Code));
   end Look_Ahead;

   procedure Look_Ahead (Item : out Character; End_Of_Line : out Boolean) is
   begin
      Look_Ahead (Current_Input, Item, End_Of_Line);
   end Look_Ahead;

   procedure Get_Immediate (File : in File_Type; Item : out Character) is
   begin
      Item := Character'Val (Query (File, Host.Op_Get_Immediate));
   end Get_Immediate;

   procedure Get_Immediate (Item : out Character) is
   begin
      Get_Immediate (Current_Input, Item);
   end Get_Immediate;

   procedure Get_Immediate
     (File : in File_Type; Item : out Character; Available : out Boolean) is
      Code : constant Integer := Query (File, Host.Op_Get_If_Available);
   begin
      Available := Code /= Host.End_Of_Line_Code;
      Item := (if Available then Character'Val (Code) else ' ');
   end Get_Immediate;

   procedure Get_Immediate (Item : out Character; Available : out Boolean) is
   begin
      Get_Immediate (Current_Input, Item, Available);
   end Get_Immediate;

   --  String Input-Output

   procedure Get (File : in File_Type; Item : out String) is
   begin
      for I in Item'Range loop
         Item (I) := Character'Val (Query (File, Host.Op_Get));
      end loop;
   end Get;

   procedure Get (Item : out String) is
   begin
      Get (Current_Input, Item);
   end Get;

   procedure Put (File : in File_Type; Item : in String) is
   begin
      if File.Number = 0 then
         raise Status_Error;  --  Even if Item has no value
      end if;
      Host.Check (Host.Put_Text (File.Number, Univ (Item), 0));
   end Put;

   procedure Put (Item : in String) is
   begin
      Put (Current_Output, Item);
   end Put;

   procedure Get_Line
     (File : in File_Type; Item : out String; Last : out Natural) is
      Text : constant String := Host.Text_Of
        (Host.Get_Text (File.Number, Host.Get_Line_Up_To, 0, Item'Length));
   begin
      Last := Item'First - 1;
      for I in Text'Range loop
         Last := Last + 1;
         Item (Last) := Text (I);
      end loop;
   end Get_Line;

   procedure Get_Line (Item : out String; Last : out Natural) is
   begin
      Get_Line (Current_Input, Item, Last);
   end Get_Line;

   function Get_Line (File : in File_Type) return String is
     (Host.Text_Of (Host.Get_Text (File.Number, Host.Get_Whole_Line, 0, 0)));

   function Get_Line return String is (Get_Line (Current_Input));

   procedure Put_Line (File : in File_Type; Item : in String) is
   begin
      if File.Number = 0 then
         raise Status_Error;  --  Even if Item has no value
      end if;
      Host.Check (Host.Put_Text (File.Number, Univ (Item), 1));
   end Put_Line;

   procedure Put_Line (Item : in String) is
   begin
      Put_Line (Current_Output, Item);
   end Put_Line;

   --  Operations used by the generic packages

   function Get_Image (File : File_Type; Kind : Integer; Width : Field)
     return String is
     (Host.Text_Of
        (Host.Get_Text (File.Number, Host.Get_Number, Kind, Width)));
   --  Read a number or literal and return its image

   procedure Scan
     (From : String; Kind : Integer; Text : out String;
      Len : out Natural; Last : out Positive) is
   --  Set Text (1 .. Len) to the image of the number or literal at the start
   --  of From, and Last to the index of its last character
      Result : constant String :=
        Host.Text_Of (Host.Scan_Number (Kind, Univ (From)));
      I : Integer := Result'First;
      Num_Used : Natural := 0;
   begin
      while Result (I) /= ' ' loop
         Num_Used := Num_Used * 10 + Character'Pos (Result (I)) - 48;
         I := I + 1;
      end loop;
      Len := Result'Last - I;
      for J in 1 .. Len loop
         Text (J) := Result (I + J);
      end loop;
      Last := From'First + Num_Used - 1;
   end Scan;

   procedure Put_Image (File : File_Type; Image : String) is
   --  Put the image of a number or literal, all on one line
   begin
      Host.Check (Host.Put_Text (File.Number, Univ (Image), 2));
   end Put_Image;

   function Blanks (N : Integer) return String is
      Result : String (1 .. (if N > 0 then N else 0)) := (others => ' ');
   begin
      return Result;
   end Blanks;

   procedure Justify (To : out String; Image : String) is
   --  Set To to Image, preceded by blanks
      Num_Blanks : constant Integer := To'Length - Image'Length;
   begin
      if Num_Blanks < 0 then
         raise Layout_Error;
      end if;
      for I in To'Range loop
         To (I) := ' ';
      end loop;
      for I in Image'Range loop
         To (To'First + Num_Blanks + I - Image'First) := Image (I);
      end loop;
   end Justify;

   package body Integer_IO is

      function Value (Image : String) return Num is
      begin
         return Num'Value (Image);
      exception
         when Constraint_Error => raise Data_Error;
      end Value;

      function Image (Item : Num; Width : Field; Base : Number_Base)
        return String is
         Result : constant String := Host.Text_Of
           (Host.Integer_Image (Integer (Item), Host.Signed, Base));
      begin
         return Blanks (Width - Result'Length) & Result;
      end Image;

      procedure Get
        (File : in File_Type; Item : out Num; Width : in Field := 0) is
      begin
         Item := Value (Get_Image (File, Host.Signed, Width));
      end Get;

      procedure Get (Item : out Num; Width : in Field := 0) is
      begin
         Item := Value (Get_Image (Current_Input, Host.Signed, Width));
      end Get;

      procedure Put
        (File : in File_Type; Item : in Num; Width : in Field := Default_Width;
         Base : in Number_Base := Default_Base) is
      begin
         Put_Image (File, Image (Item, Width, Base));
      end Put;

      procedure Put
        (Item : in Num; Width : in Field := Default_Width;
         Base : in Number_Base := Default_Base) is
      begin
         Put_Image (Current_Output, Image (Item, Width, Base));
      end Put;

      procedure Get
        (From : in String; Item : out Num; Last : out Positive) is
         Text : String (1 .. From'Length + 40);
         Len : Natural;
      begin
         Scan (From, Host.Signed, Text, Len, Last);
         Item := Value (Text (1 .. Len));
      end Get;

      procedure Put
        (To : out String; Item : in Num;
         Base : in Number_Base := Default_Base) is
      begin
         Justify (To, Image (Item, 0, Base));
      end Put;

   end Integer_IO;

   package body Modular_IO is

      function Value (Image : String) return Num is
      begin
         return Num'Value (Image);
      exception
         when Constraint_Error => raise Data_Error;
      end Value;

      --  TBD: Values above Integer'Last
      function Image (Item : Num; Width : Field; Base : Number_Base)
        return String is
         Result : constant String := Host.Text_Of
           (Host.Integer_Image (Integer (Item), Host.Modular, Base));
      begin
         return Blanks (Width - Result'Length) & Result;
      end Image;

      procedure Get
        (File : in File_Type; Item : out Num; Width : in Field := 0) is
      begin
         Item := Value (Get_Image (File, Host.Modular, Width));
      end Get;

      procedure Get (Item : out Num; Width : in Field := 0) is
      begin
         Item := Value (Get_Image (Current_Input, Host.Modular, Width));
      end Get;

      procedure Put
        (File : in File_Type; Item : in Num; Width : in Field := Default_Width;
         Base : in Number_Base := Default_Base) is
      begin
         Put_Image (File, Image (Item, Width, Base));
      end Put;

      procedure Put
        (Item : in Num; Width : in Field := Default_Width;
         Base : in Number_Base := Default_Base) is
      begin
         Put_Image (Current_Output, Image (Item, Width, Base));
      end Put;

      procedure Get
        (From : in String; Item : out Num; Last : out Positive) is
         Text : String (1 .. From'Length + 40);
         Len : Natural;
      begin
         Scan (From, Host.Modular, Text, Len, Last);
         Item := Value (Text (1 .. Len));
      end Get;

      procedure Put
        (To : out String; Item : in Num;
         Base : in Number_Base := Default_Base) is
      begin
         Justify (To, Image (Item, 0, Base));
      end Put;

   end Modular_IO;

   package body Float_IO is

      function Value (Image : String) return Num is
      begin
         return Num'Value (Image);
      exception
         when Constraint_Error => raise Data_Error;
      end Value;

      function Image (Item : Num; Fore, Aft, Exp : Field) return String is
        (Host.Text_Of
           (Host.Real_Image (Standard."real_to_univ" (Float (Item)), Fore, Aft, Exp)));

      procedure Get
        (File : in File_Type; Item : out Num; Width : in Field := 0) is
      begin
         Item := Value (Get_Image (File, Host.Real, Width));
      end Get;

      procedure Get (Item : out Num; Width : in Field := 0) is
      begin
         Item := Value (Get_Image (Current_Input, Host.Real, Width));
      end Get;

      procedure Put
        (File : in File_Type; Item : in Num; Fore : in Field := Default_Fore;
         Aft : in Field := Default_Aft; Exp : in Field := Default_Exp) is
      begin
         Put_Image (File, Image (Item, Fore, Aft, Exp));
      end Put;

      procedure Put
        (Item : in Num; Fore : in Field := Default_Fore;
         Aft : in Field := Default_Aft; Exp : in Field := Default_Exp) is
      begin
         Put_Image (Current_Output, Image (Item, Fore, Aft, Exp));
      end Put;

      procedure Get
        (From : in String; Item : out Num; Last : out Positive) is
         Text : String (1 .. From'Length + 40);
         Len : Natural;
      begin
         Scan (From, Host.Real, Text, Len, Last);
         Item := Value (Text (1 .. Len));
      end Get;

      procedure Put
        (To : out String; Item : in Num; Aft : in Field := Default_Aft;
         Exp : in Field := Default_Exp) is
      begin
         Justify (To, Image (Item, 0, Aft, Exp));
      end Put;

   end Float_IO;

   package body Fixed_IO is

      function Value (Image : String) return Num is
      begin
         return Num'Value (Image);
      exception
         when Constraint_Error => raise Data_Error;
      end Value;

      function Image (Item : Num; Fore, Aft, Exp : Field) return String is
        (Host.Text_Of
           (Host.Real_Image (Standard."real_to_univ" (Float (Item)), Fore, Aft, Exp)));

      procedure Get
        (File : in File_Type; Item : out Num; Width : in Field := 0) is
      begin
         Item := Value (Get_Image (File, Host.Real, Width));
      end Get;

      procedure Get (Item : out Num; Width : in Field := 0) is
      begin
         Item := Value (Get_Image (Current_Input, Host.Real, Width));
      end Get;

      procedure Put
        (File : in File_Type; Item : in Num; Fore : in Field := Default_Fore;
         Aft : in Field := Default_Aft; Exp : in Field := Default_Exp) is
      begin
         Put_Image (File, Image (Item, Fore, Aft, Exp));
      end Put;

      procedure Put
        (Item : in Num; Fore : in Field := Default_Fore;
         Aft : in Field := Default_Aft; Exp : in Field := Default_Exp) is
      begin
         Put_Image (Current_Output, Image (Item, Fore, Aft, Exp));
      end Put;

      procedure Get
        (From : in String; Item : out Num; Last : out Positive) is
         Text : String (1 .. From'Length + 40);
         Len : Natural;
      begin
         Scan (From, Host.Real, Text, Len, Last);
         Item := Value (Text (1 .. Len));
      end Get;

      procedure Put
        (To : out String; Item : in Num; Aft : in Field := Default_Aft;
         Exp : in Field := Default_Exp) is
      begin
         Justify (To, Image (Item, 0, Aft, Exp));
      end Put;

   end Fixed_IO;

   package body Decimal_IO is

      function Value (Image : String) return Num is
      begin
         return Num'Value (Image);
      exception
         when Constraint_Error => raise Data_Error;
      end Value;

      function Image (Item : Num; Fore, Aft, Exp : Field) return String is
        (Host.Text_Of
           (Host.Real_Image (Standard."real_to_univ" (Float (Item)), Fore, Aft, Exp)));

      procedure Get
        (File : in File_Type; Item : out Num; Width : in Field := 0) is
      begin
         Item := Value (Get_Image (File, Host.Real, Width));
      end Get;

      procedure Get (Item : out Num; Width : in Field := 0) is
      begin
         Item := Value (Get_Image (Current_Input, Host.Real, Width));
      end Get;

      procedure Put
        (File : in File_Type; Item : in Num; Fore : in Field := Default_Fore;
         Aft : in Field := Default_Aft; Exp : in Field := Default_Exp) is
      begin
         Put_Image (File, Image (Item, Fore, Aft, Exp));
      end Put;

      procedure Put
        (Item : in Num; Fore : in Field := Default_Fore;
         Aft : in Field := Default_Aft; Exp : in Field := Default_Exp) is
      begin
         Put_Image (Current_Output, Image (Item, Fore, Aft, Exp));
      end Put;

      procedure Get
        (From : in String; Item : out Num; Last : out Positive) is
         Text : String (1 .. From'Length + 40);
         Len : Natural;
      begin
         Scan (From, Host.Real, Text, Len, Last);
         Item := Value (Text (1 .. Len));
      end Get;

      procedure Put
        (To : out String; Item : in Num; Aft : in Field := Default_Aft;
         Exp : in Field := Default_Exp) is
      begin
         Justify (To, Image (Item, 0, Aft, Exp));
      end Put;

   end Decimal_IO;

   package body Enumeration_IO is

      function Value (Image : String) return Enum is
      begin
         return Enum'Value (Image);
      exception
         when Constraint_Error => raise Data_Error;
      end Value;

      function Image (Item : Enum; Set : Type_Set) return String is
         Result : String := Enum'Image (Item);
      begin
         if Set = Lower_Case and then Result (Result'First) /= ''' then
            for I in Result'Range loop
               if Result (I) in 'A' .. 'Z' then
                  Result (I) :=
                    Character'Val (Character'Pos (Result (I)) + 32);
               end if;
            end loop;
         end if;
         return Result;
      end Image;

      procedure Get (File : in File_Type; Item : out Enum) is
      begin
         Item := Value (Get_Image (File, Host.Enumeration, 0));
      end Get;

      procedure Get (Item : out Enum) is
      begin
         Item := Value (Get_Image (Current_Input, Host.Enumeration, 0));
      end Get;

      procedure Put
        (File : in File_Type; Item : in Enum;
         Width : in Field := Default_Width;
         Set : in Type_Set := Default_Setting) is
         Text : constant String := Image (Item, Set);
      begin
         Put_Image (File, Text & Blanks (Width - Text'Length));
      end Put;

      procedure Put
        (Item : in Enum; Width : in Field := Default_Width;
         Set : in Type_Set := Default_Setting) is
         Text : constant String := Image (Item, Set);
      begin
         Put_Image (Current_Output, Text & Blanks (Width - Text'Length));
      end Put;

      procedure Get
        (From : in String; Item : out Enum; Last : out Positive) is
         Text : String (1 .. From'Length + 40);
         Len : Natural;
      begin
         Scan (From, Host.Enumeration, Text, Len, Last);
         Item := Value (Text (1 .. Len));
      end Get;

      procedure Put
        (To : out String; Item : in Enum;
         Set : in Type_Set := Default_Setting) is
         Text : constant String := Image (Item, Set);
      begin
         if Text'Length > To'Length then
            raise Layout_Error;
         end if;
         for I in 0 .. To'Length - 1 loop
            To (To'First + I) :=
              (if I < Text'Length then Text (Text'First + I) else ' ');
         end loop;
      end Put;

   end Enumeration_IO;

end Ada.Text_IO;
