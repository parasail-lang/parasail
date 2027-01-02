--  Components of indefinite subtypes
with Ada.Containers.Vectors;
with Ada.Text_IO; use Ada.Text_IO;
procedure Components is

   type Value (Len : Natural) is record
      Data : String (1 .. Len);
   end record;

   type Person is record
      First, Last : String;
      Town        : String := "unknown";
      Code        : String (1 .. 2) := "--";
      Note        : Value := (4, "none");
   end record;

   procedure Show (P : Person) is
   begin
      Put_Line (P.First & "," & P.Last & "," & P.Town & "," & P.Code & ","
                & P.Note.Data);
   end Show;

   package Person_Vectors is new Ada.Containers.Vectors (Positive, Person);

   type Person_Access is access Person;
   type Strings is array (Positive range <>) of String;
   type Table is array (1 .. 2, 1 .. 2) of String;
   type Values is array (1 .. 2) of Value;

   type Root (N : Natural) is tagged record
      Name : String;
      Part : String (1 .. N) := (others => '.');
   end record;
   type Extension is new Root with record
      More : String;
   end record;

   type Variant (Is_Text : Boolean := False) is record
      case Is_Text is
         when True => Text : String;
         when False => Number : Integer := 0;
      end case;
   end record;

   protected Store is
      procedure Set (S : String);
      function Get return String;
   private
      Current : String;
   end Store;

   protected body Store is
      procedure Set (S : String) is
      begin
         Current := S;
      end Set;
      function Get return String is (Current);
   end Store;

   A, B   : Person;
   People : Person_Vectors.Vector;
   Ptr    : constant Person_Access := new Person;
   List   : Strings;
   Square : Table;
   Two    : Values := ((1, "a"), (2, "bc"));
   Ext    : Extension (2);
   Var    : Variant;

   function Same return Person_Access is (Ptr);
begin
   Show (A);
   A.First := "George";
   A.Last := "Washington";
   A.Town := "Mt Vernon";
   A.Note := (3, "abc");
   Show (A);
   B := A;
   B.Last := "W.";
   Show (B);
   Show (A);
   B := (First => "X", Last => "Y", others => <>);
   Show (B);
   B.First := "aGeorgeb";
   B.First := B.First (2 .. 7);
   B := (A with delta First => B.First);
   Put_Line (B.First'First'Image & " " & Boolean'Image (A = B));
   begin
      A.Code := "ABC";
   exception
      when Constraint_Error => Put_Line ("Code is constrained");
   end;
   begin
      A.Note.Data := "abcd";
   exception
      when Constraint_Error => Put_Line ("Data is constrained");
   end;

   People.Append (A);
   People.Append (B);
   People (1).Town := "Mount Vernon";
   for P of People loop
      P.Last := P.Last & "!";
      Show (P);
   end loop;

   Ptr.First := "Abraham";
   Ptr.all.Last := "Lincoln";
   Same.Town := "Springfield";
   Show (Ptr.all);

   Put_Line (List'Length'Image);
   List := ("one", "three");
   List (1) := "eleven";
   List := List & "seven";
   for S of List loop
      S := S & ".";
      Put (S);
   end loop;
   New_Line;

   Square (1, 2) := "q";
   Put_Line (Square (1, 1)'Length'Image & Square (1, 2));
   Square := [others => ["r", others => <>]];
   Put_Line (Square (2, 1) & Square (2, 2)'Length'Image);

   Two (1) := (5, "abcde");
   Two (2) := Two (1);
   Put_Line (Two (2).Data);

   Ext.Name := "name";
   Ext.More := "more";
   Put_Line (Ext.Name & Ext.Part & Ext.More);
   Ext := (2, "n", "12", "m");
   Put_Line (Ext.Name & Ext.Part & Ext.More);

   Var := (True, "text");
   Var.Text := "longer text";
   Put_Line (Var.Text);

   Store.Set ("abc");
   Store.Set ("defgh");
   Put_Line (Store.Get);
end Components;
