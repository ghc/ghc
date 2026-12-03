TOP=../../..
include $(TOP)/mk/boilerplate.mk
include $(TOP)/mk/test.mk

# Verify that the object files aren't linked by clobbering them.
T25090a:
	'$(TEST_HC)' -c -fbyte-code-and-object-code C.hs-boot
	'$(TEST_HC)' -c -fbyte-code-and-object-code B.hs
	'$(TEST_HC)' -c -fbyte-code-and-object-code C.hs
	echo 'corrupt' > B.o
	echo 'corrupt' > C.o
	echo 'corrupt' > C.o-boot
	'$(TEST_HC)' -c -fbyte-code-and-object-code D.hs
	echo 'corrupt' > D.o
	'$(TEST_HC)' -c -fbyte-code-and-object-code -fprefer-byte-code A.hs
	'$(TEST_HC)' -fbyte-code-and-object-code -fprefer-byte-code A.o -o exe
	./exe

T25090b:
	'$(TEST_HC)' -fbyte-code-and-object-code -fprefer-byte-code A -o exe -v0
	./exe

# Like T25090a, but get bytecode for splicing from simplified core in the interface files.
T25090c:
	'$(TEST_HC)' -c -fwrite-if-simplified-core C.hs-boot
	'$(TEST_HC)' -c -fwrite-if-simplified-core B.hs
	'$(TEST_HC)' -c -fwrite-if-simplified-core C.hs
	echo 'corrupt' > B.o
	echo 'corrupt' > C.o
	echo 'corrupt' > C.o-boot
	'$(TEST_HC)' -c -fwrite-if-simplified-core D.hs
	echo 'corrupt' > D.o
	'$(TEST_HC)' -c -fwrite-if-simplified-core -fprefer-byte-code A.hs
	'$(TEST_HC)' A.o -o exe
	./exe

# Recompilation checking with '-fprefer-byte-code'
T25090d:
	'$(TEST_HC)' -c -fbyte-code-and-object-code C.hs-boot
	'$(TEST_HC)' -c -fbyte-code-and-object-code B.hs
	'$(TEST_HC)' -c -fbyte-code-and-object-code C.hs
	'$(TEST_HC)' -c -fbyte-code-and-object-code D.hs
	'$(TEST_HC)' -c -fbyte-code-and-object-code -fprefer-byte-code A.hs
	'$(TEST_HC)' -c -fbyte-code-and-object-code -fprefer-byte-code A.hs

# Corrupt gbc files, must use object files.
# 36 bytes is persistentBytecodeHeaderSize in GHC.ByteCode.Serialize.
T25090e:
	'$(TEST_HC)' -c -fbyte-code-and-object-code C.hs-boot
	'$(TEST_HC)' -c -fbyte-code-and-object-code B.hs
	'$(TEST_HC)' -c -fbyte-code-and-object-code C.hs
	'$(TEST_HC)' -c -fbyte-code-and-object-code D.hs
	head -c 36 B.gbc > B.gbc.tmp && mv B.gbc.tmp B.gbc
	head -c 36 C.gbc > C.gbc.tmp && mv C.gbc.tmp C.gbc
	head -c 36 D.gbc > D.gbc.tmp && mv D.gbc.tmp D.gbc
	'$(TEST_HC)' -c -fbyte-code-and-object-code A.hs
	'$(TEST_HC)' -fbyte-code-and-object-code A.o -o exe
	./exe
