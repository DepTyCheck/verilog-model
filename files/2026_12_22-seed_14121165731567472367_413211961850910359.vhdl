-- Seed: 14121165731567472367,413211961850910359

library ieee;
use ieee.std_logic_1164.all;

entity zzygis is
  port (j : out std_logic; fa : in real);
end zzygis;

architecture zp of zzygis is
  
begin
  -- Multi-driven assignments
  j <= '1';
  j <= j;
end zp;

library ieee;
use ieee.std_logic_1164.all;

entity i is
  port (gmv : buffer real; bnch : in std_logic; cnfjp : in integer);
end i;

library ieee;
use ieee.std_logic_1164.all;

architecture dlwt of i is
  signal ayqxqfm : real;
  signal qmbbapkubk : std_logic;
begin
  hq : entity work.zzygis
    port map (j => qmbbapkubk, fa => gmv);
  ec : entity work.zzygis
    port map (j => qmbbapkubk, fa => ayqxqfm);
  
  -- Multi-driven assignments
  qmbbapkubk <= '0';
  qmbbapkubk <= 'H';
  qmbbapkubk <= bnch;
  qmbbapkubk <= 'Z';
end dlwt;

library ieee;
use ieee.std_logic_1164.all;

entity icggh is
  port (fiwzjrvvx : inout boolean; ujddmc : in integer; vrejyiwv : buffer std_logic; kamc : linkage std_logic_vector(1 to 2));
end icggh;

library ieee;
use ieee.std_logic_1164.all;

architecture rlmibwwesa of icggh is
  signal wcw : real;
  signal s : std_logic;
  signal bojf : std_logic;
  signal bgb : real;
  signal xt : real;
begin
  a : entity work.zzygis
    port map (j => vrejyiwv, fa => xt);
  xgltvocrkw : entity work.i
    port map (gmv => bgb, bnch => bojf, cnfjp => ujddmc);
  intthl : entity work.zzygis
    port map (j => vrejyiwv, fa => xt);
  yzroxanpn : entity work.zzygis
    port map (j => s, fa => wcw);
  
  -- Single-driven assignments
  xt <= xt;
  fiwzjrvvx <= TRUE;
  
  -- Multi-driven assignments
  s <= vrejyiwv;
  bojf <= vrejyiwv;
  vrejyiwv <= vrejyiwv;
end rlmibwwesa;



-- Seed after: 12173150046960186105,413211961850910359
