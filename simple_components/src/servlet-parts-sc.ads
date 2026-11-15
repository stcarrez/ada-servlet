-----------------------------------------------------------------------
--  servlet-parts-sc -- Servlet Parts on top of Simple Components
--  Copyright (C) 2026 Stephane Carrez
--  Written by Stephane Carrez (Stephane.Carrez@gmail.com)
--  SPDX-License-Identifier: Apache-2.0
-----------------------------------------------------------------------

with Ada.Containers.Vectors;
with Ada.Strings.Unbounded;

--  The `Servlet.Parts.SC` package implements Servlet parts on top of the
--  HTTP multipart support provided by Simple Components.
package Servlet.Parts.SC is

   --  ------------------------------
   --  Multi part content
   --  ------------------------------
   --  The <b>SC_Part</b> type describes a mime part received in a request.
   --  The content is stored in a local file and several operations are provided
   --  to manage the content.
   type SC_Part is new Part with record
      Name         : Ada.Strings.Unbounded.Unbounded_String;
      Filename     : Ada.Strings.Unbounded.Unbounded_String;
      Content_Type : Ada.Strings.Unbounded.Unbounded_String;
      Content      : Ada.Strings.Unbounded.Unbounded_String;
      Local_File   : Ada.Strings.Unbounded.Unbounded_String;
   end record;
   type SC_Part_Ptr is access all SC_Part;

   --  Get the size of the mime part.
   overriding
   function Get_Size (Data : in SC_Part) return Natural;

   --  Get the content name submitted in the mime part.
   overriding
   function Get_Name (Data : in SC_Part) return String;

   --  Get the path of the local file which contains the part.
   overriding
   function Get_Local_Filename (Data : in SC_Part) return String;

   --  Get the content type of the part.
   overriding
   function Get_Content_Type (Data : in SC_Part) return String;

   --  List of parts received in a multipart request.
   package Part_Vectors is new Ada.Containers.Vectors (Positive, SC_Part_Ptr);
   type Part_List is access all Part_Vectors.Vector;

   --  Allocate a new empty part list.
   procedure New_Part_List (Parts : out Part_List);

   --  Clear the part list.
   procedure Clear_Part_List (Parts : in out Part_List);

   --  Set the directory where the part content is saved.
   procedure Set_Upload_Directory (Path : in String);

   --  Create a part and append it to the <b>Parts</b> list.  The part content
   --  is saved in a local file in the upload directory.
   procedure Create_Part (Parts        : in Part_List;
                          Name         : in String;
                          Filename     : in String;
                          Content_Type : in String;
                          Content      : in String);

   --  Build a part instance from the part at the given position and execute
   --  the <b>Process</b> operation.
   procedure Process_Part (Parts    : in Part_List;
                           Position : in Positive;
                           Process  : not null access
                             procedure (Part : in Servlet.Parts.Part'Class));

   --  Build a part instance identified by <b>Id</b> and execute the <b>Process</b>
   --  operation.
   procedure Process_Part (Parts   : in Part_List;
                           Id      : in String;
                           Process : not null access
                             procedure (Part : in Servlet.Parts.Part'Class));

end Servlet.Parts.SC;
