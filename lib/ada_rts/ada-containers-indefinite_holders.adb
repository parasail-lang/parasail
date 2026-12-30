with Ada.Unchecked_Deallocation;

package body Ada.Containers.Indefinite_Holders is

   procedure Free is new Ada.Unchecked_Deallocation
     (Element_Type, Element_Access);
   procedure Free is new Ada.Unchecked_Deallocation
     (Holder_Data, Data_Access);

   procedure Check_Element (Container : Holder) is
   --  Raise Program_Error if tampering with the element is prohibited
   begin
      if Container.Data /= null then
         Tampering.Check_Elements (Container.Data.Counts);
      end if;
   end Check_Element;

   procedure Check_Not_Empty (Container : Holder) is
   begin
      if Container.Data = null then
         raise Constraint_Error with "The holder is empty";
      end if;
   end Check_Not_Empty;

   overriding procedure Adjust (Container : in out Holder) is
      Source : constant Data_Access := Container.Data;
   begin
      Container.Data := null;
      if Source /= null then
         Container.Data := new Holder_Data;
         Container.Data.Item := new Element_Type'(Source.Item.all);
      end if;
   end Adjust;

   overriding procedure Finalize (Container : in out Holder) is
   begin
      Check_Element (Container);
      if Container.Data /= null then
         if Container.Data.Item /= null then
            Free (Container.Data.Item);
         end if;
         Free (Container.Data);
      end if;
   end Finalize;

   function Empty_Holder return Holder is
   begin
      return Result : Holder;
   end Empty_Holder;

   function Empty return Holder is
   begin
      return Result : Holder;
   end Empty;

   function To_Holder (New_Item : Element_Type) return Holder is
   begin
      return Result : Holder do
         Replace_Element (Result, New_Item);
      end return;
   end To_Holder;

   overriding function "=" (Left, Right : Holder) return Boolean is
   begin
      if Left.Data = Right.Data then
         return True;
      elsif Left.Data = null or else Right.Data = null then
         return False;
      end if;
      return Left.Data.Item.all = Right.Data.Item.all;
   end "=";

   function Tampering_With_The_Element_Prohibited
     (Container : Holder) return Boolean is
     (Container.Data /= null
      and then Tampering.Elements_Prohibited (Container.Data.Counts));

   function Is_Empty (Container : Holder) return Boolean is
     (Container.Data = null);

   procedure Clear (Container : in out Holder) is
   begin
      Finalize (Container);
   end Clear;

   function Element (Container : Holder) return Element_Type is
   begin
      Check_Not_Empty (Container);
      return Container.Data.Item.all;
   end Element;

   procedure Replace_Element
     (Container : in out Holder; New_Item : Element_Type)
   is
      Item : Element_Access;
   begin
      Check_Element (Container);
      Item := new Element_Type'(New_Item);
      --  New_Item can be part of the old element
      if Container.Data = null then
         Container.Data := new Holder_Data;
      else
         Free (Container.Data.Item);
      end if;
      Container.Data.Item := Item;
   end Replace_Element;

   procedure Query_Element
     (Container : Holder;
      Process : not null access procedure (Element : Element_Type))
   is
      Mark : Tampering.Mark;
   begin
      Check_Not_Empty (Container);
      Mark.Start (Container.Data.Counts'Access, With_Elements => True);
      Process (Container.Data.Item.all);
   end Query_Element;

   procedure Update_Element
     (Container : in out Holder;
      Process : not null access procedure (Element : in out Element_Type))
   is
      Mark : Tampering.Mark;
   begin
      Check_Not_Empty (Container);
      Mark.Start (Container.Data.Counts'Access, With_Elements => True);
      Process (Container.Data.Item.all);
   end Update_Element;

   function Constant_Reference
     (Container : Holder) return Constant_Reference_Type is
   begin
      Check_Not_Empty (Container);
      return Result : Constant_Reference_Type do
         Result.Element := Container.Data.Item;
         Result.Mark.Start (Container.Data.Counts'Access);
      end return;
   end Constant_Reference;

   function Reference (Container : in out Holder) return Reference_Type is
   begin
      Check_Not_Empty (Container);
      return Result : Reference_Type do
         Result.Element := Container.Data.Item;
         Result.Mark.Start (Container.Data.Counts'Access);
      end return;
   end Reference;

   procedure Assign (Target : in out Holder; Source : Holder) is
   begin
      if Target.Data = Source.Data then
         null;
      elsif Source.Data = null then
         Clear (Target);
      else
         Replace_Element (Target, Source.Data.Item.all);
      end if;
   end Assign;

   function Copy (Source : Holder) return Holder is (Source);

   procedure Move (Target : in out Holder; Source : in out Holder) is
   begin
      Check_Element (Target);
      Check_Element (Source);
      if Target.Data /= Source.Data then
         Finalize (Target);
         Target.Data := Source.Data;
         Source.Data := null;
      end if;
   end Move;

   procedure Swap (Left, Right : in out Holder) is
      Data : constant Data_Access := Left.Data;
   begin
      Check_Element (Left);
      Check_Element (Right);
      Left.Data := Right.Data;
      Right.Data := Data;
   end Swap;

   procedure Put_Image
     (Buffer : in out Ada.Strings.Text_Buffers.Root_Buffer_Type'Class;
      Arg    : in Holder) is
   begin
      Buffer.Put ("[");
      if Arg.Data /= null then
         Element_Type'Put_Image (Buffer, Arg.Data.Item.all);
      end if;
      Buffer.Put ("]");
   end Put_Image;

   procedure Read_Items
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : out Holder)
   is
      Is_Empty : Boolean;
   begin
      Clear (Item);
      Boolean'Read (Stream, Is_Empty);
      if not Is_Empty then
         Replace_Element (Item, Element_Type'Input (Stream));
      end if;
   end Read_Items;

   procedure Write_Items
     (Stream : not null access Ada.Streams.Root_Stream_Type'Class;
      Item   : in Holder) is
   begin
      Boolean'Write (Stream, Item.Data = null);
      if Item.Data /= null then
         Element_Type'Output (Stream, Item.Data.Item.all);
      end if;
   end Write_Items;

end Ada.Containers.Indefinite_Holders;
