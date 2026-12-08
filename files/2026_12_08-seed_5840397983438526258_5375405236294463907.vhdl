-- Seed: 5840397983438526258,5375405236294463907

library ieee;
use ieee.std_logic_1164.all;

entity uiwtwxpuop is
  port (gblpzszkfu : buffer std_logic; gngln : buffer boolean);
end uiwtwxpuop;

architecture hd of uiwtwxpuop is
  
begin
  -- Single-driven assignments
  gngln <= TRUE;
  
  -- Multi-driven assignments
  gblpzszkfu <= '0';
  gblpzszkfu <= 'L';
  gblpzszkfu <= gblpzszkfu;
  gblpzszkfu <= '-';
end hd;

entity zsmw is
  port (ijhq : in integer);
end zsmw;

library ieee;
use ieee.std_logic_1164.all;

architecture eggjsankk of zsmw is
  signal kzympxo : boolean;
  signal mtw : std_logic;
  signal fzfh : boolean;
  signal vwql : boolean;
  signal gjhiun : std_logic;
begin
  pau : entity work.uiwtwxpuop
    port map (gblpzszkfu => gjhiun, gngln => vwql);
  vst : entity work.uiwtwxpuop
    port map (gblpzszkfu => gjhiun, gngln => fzfh);
  netbpldwwf : entity work.uiwtwxpuop
    port map (gblpzszkfu => mtw, gngln => kzympxo);
  
  -- Multi-driven assignments
  gjhiun <= gjhiun;
  gjhiun <= 'H';
  gjhiun <= gjhiun;
end eggjsankk;

entity yktb is
  port (lnczpeof : in time; mris : out time);
end yktb;

library ieee;
use ieee.std_logic_1164.all;

architecture abg of yktb is
  signal ajktpqela : boolean;
  signal edrx : boolean;
  signal zsoqm : std_logic;
  signal ifdvbcr : boolean;
  signal tgggetdhhx : std_logic;
begin
  gjuhl : entity work.uiwtwxpuop
    port map (gblpzszkfu => tgggetdhhx, gngln => ifdvbcr);
  bcetqbeisn : entity work.uiwtwxpuop
    port map (gblpzszkfu => zsoqm, gngln => edrx);
  nfelrem : entity work.uiwtwxpuop
    port map (gblpzszkfu => zsoqm, gngln => ajktpqela);
  
  -- Single-driven assignments
  mris <= mris;
  
  -- Multi-driven assignments
  tgggetdhhx <= '0';
  tgggetdhhx <= tgggetdhhx;
end abg;



-- Seed after: 18415260140689415750,5375405236294463907
