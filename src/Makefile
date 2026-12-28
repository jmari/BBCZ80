
DOCKER_IMG = z88dk/z88dk
DOCKER_RUN = docker run -i -u $(shell id -u):$(shell id -g) -v .:/src -w /src $(DOCKER_IMG)
AS = $(DOCKER_RUN) z88dk-z80asm 
#version estatica vdudrv.asm se exluye 
BINFOLDER =../bin/msx/
SRCS = dist.asm net.asm cmos.asm mapper.asm msx.asm execloop.asm main.asm exec.asm eval.asm asmb.asm  math.asm data.asm
SRCSA = ./extensions/soundbios.asm  
SRCSB = ./extensions/grxextbios.asm ./extensions/luttables.asm ./extensions/vdpsub.asm ./extensions/vduemu.asm 
SRCSC = ./extensions/ld.asm mapper.asm 
SRCSD = ./extensions/ppibios.asm 

#ADVANCED GAMING EXTENSION
SRCSE = ./extensions/agxbios.asm 
#mode7
SRCSF = ./extensions/ttxbios.asm
#msx music
SRCSG = ./extensions/fmbios.asm 

SRCSH = ./extensions/dosbios.asm

dos.lib: $(SRCSH)
	$(AS) -s -m -l -mz80 -b $(SRCSH) -o$@
	mv ./$@ $(BINFOLDER)

bbcbasic.com: $(SRCS)
	$(AS) -s -m -l -mz80 -b $(SRCS) -o$@ 
	mv ./$@ $(BINFOLDER)
ttx.lib: $(SRCSE)
	$(AS) -s -m -l -mz80 -b $(SRCSF) -o$@
	mv ./$@ $(BINFOLDER)
agx.lib: $(SRCSE)
	$(AS) -s -m -l -mz80 -b $(SRCSE) -o$@
	mv ./$@ $(BINFOLDER)
ppi.lib: $(SRCSD)
	$(AS) -s -m -l -mz80 -b $(SRCSD) -o$@
	mv ./$@ $(BINFOLDER)
grx.lib: $(SRCSB)
	$(AS) -s -m -l -mz80 -b $(SRCSB) -o$@
	mv ./$@ $(BINFOLDER)
sound.lib: $(SRCSA)
	$(AS) -s -m -l -mz80 -b $(SRCSA) -o$@
	mv ./$@ $(BINFOLDER)
fm.lib: $(SRCSG)
	$(AS) -s -m -l -mz80 -b $(SRCSG) -o$@
	mv ./$@ $(BINFOLDER)

#load extension cmd 
ld.com: $(SRCSC)
	$(AS) -s -m -l -mz80 -b $(SRCSC) -o$@
	mv ./$@ $(BINFOLDER)


clean:
	rm -f *.o *.err *.lis *.map *.com *.bin *.sym *.def
	rm -f ./extensions/*.o ./extensions/*.err ./extensions/*.lis ./extensions/*.map ./extensions/*.com ./extensions/*.bin ./extensions/*.sym ./extensions/*.def
	rm -f $(BINFOLDER)/*.com $(BINFOLDER)/*.lib