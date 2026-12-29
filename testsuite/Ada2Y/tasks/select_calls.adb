--  Timed and conditional entry calls whose parameters call entries themselves,
--  RM 9.7.2 (4/2), 9.7.3 (3).  Only the outer call is timed or conditional.
with Ada.Text_IO; use Ada.Text_IO;
procedure Select_Calls is
   Failure : exception;

   task Slow is
      entry Get (X : out Integer);
      entry Stop;
   end Slow;
   task body Slow is
   begin
      loop
         delay 0.02;
         select
            accept Get (X : out Integer) do X := 7; end Get;
         or
            accept Stop;
            exit;
         end select;
      end loop;
   end Slow;

   function Value return Integer is
      --  Waits for the entry
      X : Integer := 0;
   begin
      Slow.Get (X);
      return X;
   end Value;

   function Wait_Time (D : Duration; Name : String) return Duration is
   begin
      Put_Line ("  delay expression of " & Name);
      return D;
   end Wait_Time;

   function Noted (X : Integer) return Integer is
   begin
      Put_Line ("  parameter" & X'Image);
      return X;
   end Noted;

   function Bad return Integer is
   begin
      raise Failure;
      return 1;
   end Bad;

   protected type Box (Is_Open : Boolean) is
      entry Put (X : Integer; Y : in out Integer);
      entry Pick (1 .. 3) (S : String := "default"; N : Integer := 4);
      procedure Open;
   private
      Now_Open : Boolean := Is_Open;
   end Box;
   protected body Box is
      entry Put (X : Integer; Y : in out Integer) when Now_Open is
      begin
         Y := Y + X;
      end Put;
      entry Pick (for I in 1 .. 3) (S : String := "default"; N : Integer := 4)
        when Now_Open and I = 2 is
      begin
         Put_Line ("  " & S & I'Image & N'Image);
      end Pick;
      procedure Open is
      begin
         Now_Open := True;
      end Open;
   end Box;

   type Box_Ptr is access Box;
   Closed : Box (False);
   Opened : Box (True);
   Ptr    : constant Box_Ptr := new Box (True);
   Arr    : array (1 .. 2) of Integer := (10, 20);

   package Names is
      procedure Put_Closed (X : Integer; Y : in out Integer)
        renames Closed.Put;
      procedure Put_Opened (X : Integer; Y : in out Integer)
        renames Opened.Put;
   end Names;

   generic
      with function Next return Integer;
   procedure Try (B : in out Box);
   procedure Try (B : in out Box) is
   begin
      select
         B.Put (Next, Arr (1));
         Put_Line ("generic: called" & Arr (1)'Image);
      else
         Put_Line ("generic: not called" & Arr (1)'Image);
      end select;
   end Try;
   procedure Try_Value is new Try (Value);
begin
   select
      Closed.Put (Value, Arr (2));
      Put_Line ("1: wrong");
   else
      Put_Line ("1: not called" & Arr (2)'Image);
   end select;

   select
      Closed.Put (Value, Arr (2));
      Put_Line ("2: wrong");
   or
      delay 0.01;
      Put_Line ("2: too late" & Arr (2)'Image);
   end select;

   select
      Opened.Put (Value, Arr (2));
      Put_Line ("3: called" & Arr (2)'Image);
   else
      Put_Line ("3: wrong");
   end select;

   select
      Ptr.Put (Y => Arr (1), X => Value);
      Put_Line ("4: called" & Arr (1)'Image);
   or
      delay 0.001;
      Put_Line ("4: wrong");
   end select;

   --  The delay expression is evaluated after the parameters
   select
      Closed.Put (Noted (1), Arr (2));
      Put_Line ("5: wrong");
   or
      delay Wait_Time (0.01, "5");
      Put_Line ("5: too late");
   end select;

   --  Families and defaults
   select
      Opened.Pick (2);
      Put_Line ("6: called");
   else
      Put_Line ("6: wrong");
   end select;
   select
      Ptr.all.Pick (2) (N => Value);
      Put_Line ("7: called");
   or
      delay 0.0;
      Put_Line ("7: wrong");
   end select;
   select
      Opened.Pick (1) ("closed");
      Put_Line ("8: wrong");
   or
      delay -1.0;
      Put_Line ("8: too late");
   end select;

   --  An entry call after one that has failed is an ordinary one
   begin
      select
         Closed.Put (Bad, Arr (1));
         Put_Line ("9: wrong");
      else
         Put_Line ("9: wrong");
      end select;
   exception
      when Failure =>
         Put_Line ("9: failure," & Value'Image);
   end;

   --  Entries renamed as procedures
   select
      Names.Put_Opened (1, Arr (1));
      Put_Line ("10: called" & Arr (1)'Image);
   else
      Put_Line ("10: wrong");
   end select;
   select
      Names.Put_Closed (1, Arr (1));
      Put_Line ("11: wrong");
   or
      delay 0.01;
      Put_Line ("11: too late" & Arr (1)'Image);
   end select;

   Try_Value (Closed);
   Try_Value (Opened);
   Closed.Open;
   Try_Value (Closed);
   Slow.Stop;

   select
      Slow.Stop;
      Put_Line ("12: wrong");
   or
      delay 5.0;
      Put_Line ("12: wrong");
   end select;
exception
   when Tasking_Error =>
      Put_Line ("12: Tasking_Error");
end Select_Calls;
