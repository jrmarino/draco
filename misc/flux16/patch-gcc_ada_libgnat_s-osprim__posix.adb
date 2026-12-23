--- gcc/ada/libgnat/s-osprim__posix.adb.orig	2026-12-23 18:11:03 UTC
+++ gcc/ada/libgnat/s-osprim__posix.adb
@@ -48,7 +48,7 @@ package body System.OS_Primitives is
       function gettimeofday
         (Tv : access C_Time.timeval;
          Tz : System.Address := System.Null_Address) return Integer;
-      pragma Import (C, gettimeofday, "gettimeofday");
+      pragma Import (C, gettimeofday, "__gnat_gettimeofday");
 
    begin
       --  The return codes for gettimeofday are as follows (from man pages):
