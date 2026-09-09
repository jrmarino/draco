--- gcc/config/netbsd-elf.h.orig	2026-09-09 21:49:22 UTC
+++ gcc/config/netbsd-elf.h
@@ -80,8 +80,8 @@ along with GCC; see the file COPYING3.  If not see
   "%{assert*} %{R*} %{rpath*} \
    %{shared:-shared} \
    %{symbolic:-Bsymbolic} \
+   %{!static:-rpath @PREFIX@/@GCCAUX@/lib:@LOCALBASE@/lib} \
    %{!shared: \
-     -dc -dp \
      %{!nostdlib: \
        %{!r: \
 	 %{!e*:-e %(netbsd_entry_point)}}} \
@@ -101,6 +101,9 @@ along with GCC; see the file COPYING3.  If not see
 #undef SUBTARGET_EXTRA_SPECS
 #define SUBTARGET_EXTRA_SPECS   NETBSD_SUBTARGET_EXTRA_SPECS
 
+/* Define this to be nonzero if static stack checking is supported. */
+#define STACK_CHECK_STATIC_BUILTIN 1
+
 /* Use --as-needed -lgcc_s for eh support.  */
 #ifdef HAVE_LD_AS_NEEDED
 #define USE_LD_AS_NEEDED 1
