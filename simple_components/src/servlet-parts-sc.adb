-----------------------------------------------------------------------
--  servlet-parts-sc -- Servlet Parts on top of Simple Components
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

with Ada.Directories;
with Ada.Streams.Stream_IO;
with Ada.Unchecked_Deallocation;

with Util.Concurrent.Counters;
with Util.Strings;
with Util.Log.Loggers;
with Util.Files;

package body Servlet.Parts.SC is

   use Ada.Strings.Unbounded;

   Log : constant Util.Log.Loggers.Logger
     := Util.Log.Loggers.Create ("Servlet.Parts.SC");

   --  Directory where the part content is saved.
   Upload_Directory : Unbounded_String := To_Unbounded_String ("upload");

   --  Counter used to generate unique local file names.
   File_Counter : Util.Concurrent.Counters.Counter;

   ----------------------
   --  Set the directory where the part content is saved.
   ----------------------
   procedure Set_Upload_Directory (Path : in String) is
   begin
      if Path'Length > 0 then
         Upload_Directory := To_Unbounded_String (Path);
      end if;
   end Set_Upload_Directory;

   ----------------------
   --  Get the size of the mime part.
   ----------------------
   overriding
   function Get_Size (Data : in SC_Part) return Natural is
   begin
      return Length (Data.Content);
   end Get_Size;

   ----------------------
   --  Get the content name submitted in the mime part.
   ----------------------
   overriding
   function Get_Name (Data : in SC_Part) return String is
   begin
      if Length (Data.Filename) > 0 then
         return To_String (Data.Filename);
      else
         return To_String (Data.Name);
      end if;
   end Get_Name;

   ----------------------
   --  Get the path of the local file which contains the part.
   ----------------------
   overriding
   function Get_Local_Filename (Data : in SC_Part) return String is
   begin
      return To_String (Data.Local_File);
   end Get_Local_Filename;

   ----------------------
   --  Get the content type of the part.
   ----------------------
   overriding
   function Get_Content_Type (Data : in SC_Part) return String is
   begin
      return To_String (Data.Content_Type);
   end Get_Content_Type;

   ----------------------
   --  Allocate a new empty part list.
   ----------------------
   procedure New_Part_List (Parts : out Part_List) is
   begin
      Parts := new Part_Vectors.Vector;
   end New_Part_List;

   ----------------------
   --  Clear the part list.
   ----------------------
   procedure Clear_Part_List (Parts : in out Part_List) is
      procedure Process (Part : in out SC_Part_Ptr);
      procedure Free_Part is
        new Ada.Unchecked_Deallocation
          (Object => SC_Part,
           Name => SC_Part_Ptr);
      procedure Free is
        new Ada.Unchecked_Deallocation
          (Object => Part_Vectors.Vector,
           Name => Part_List);

      procedure Process (Part : in out SC_Part_Ptr) is
      begin
         Log.Debug ("Free part {0}", To_String (Part.Filename));
         begin
            Util.Files.Delete_File (To_String (Part.Local_File));

         exception
            when E : others =>
               Log.Error ("Deletion of " & To_String (Part.Local_File) & " failed", E);
         end;
         Free_Part (Part);
      end Process;
   begin
      if Parts /= null then
         for Iter in Parts.Iterate loop
            Parts.Update_Element (Iter, Process'Access);
         end loop;
         Part_Vectors.Clear (Parts.all);
      end if;
      Free (Parts);
   end Clear_Part_List;

   ----------------------
   --  Create a part and append it to the <b>Parts</b> list.
   ----------------------
   procedure Create_Part (Parts        : in Part_List;
                          Name         : in String;
                          Filename     : in String;
                          Content_Type : in String;
                          Content      : in String) is
      Dir  : constant String := To_String (Upload_Directory);
      Nb   : Integer;
      File : Ada.Streams.Stream_IO.File_Type;
   begin
      Util.Concurrent.Counters.Increment (File_Counter, Nb);
      if not Ada.Directories.Exists (Dir) then
         Ada.Directories.Create_Directory (Dir);
      end if;
      declare
         Local_Path : constant String := Dir & '/' & "part-" & Util.Strings.Image (Nb);
         P          : constant SC_Part_Ptr := new SC_Part;
      begin
         Log.Info ("Saving part {0}", Local_Path);
         Ada.Streams.Stream_IO.Create (File, Ada.Streams.Stream_IO.Out_File, Local_Path);
         String'Write (Ada.Streams.Stream_IO.Stream (File), Content);
         Ada.Streams.Stream_IO.Close (File);
         P.Name         := To_Unbounded_String (Name);
         P.Filename     := To_Unbounded_String (Filename);
         P.Content_Type := To_Unbounded_String (Content_Type);
         P.Content      := To_Unbounded_String (Content);
         P.Local_File   := To_Unbounded_String (Local_Path);
         Part_Vectors.Append (Parts.all, P);
      end;
   end Create_Part;

   ----------------------
   --  Build a part instance from the part at the given position and execute
   --  the <b>Process</b> operation.
   ----------------------
   procedure Process_Part (Parts    : in Part_List;
                           Position : in Positive;
                           Process  : not null access
                             procedure (Part : in Servlet.Parts.Part'Class)) is
   begin
      Process (Part_Vectors.Element (Parts.all, Position).all);
   end Process_Part;

   ----------------------
   --  Build a part instance identified by <b>Id</b> and execute the <b>Process</b>
   --  operation.
   ----------------------
   procedure Process_Part (Parts   : in Part_List;
                           Id      : in String;
                           Process : not null access
                             procedure (Part : in Servlet.Parts.Part'Class)) is
   begin
      for P of Parts.all loop
         if To_String (P.Name) = Id then
            Process (P.all);
            return;
         end if;
      end loop;
   end Process_Part;

end Servlet.Parts.SC;
