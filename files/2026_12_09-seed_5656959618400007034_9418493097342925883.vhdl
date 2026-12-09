-- Seed: 5656959618400007034,9418493097342925883

entity pgbxv is
  port (uygs : inout character; fsb : in time);
end pgbxv;

architecture f of pgbxv is
  
begin
  -- Single-driven assignments
  uygs <= uygs;
end f;

entity ddjiilbbro is
  port (ysjg : out real; bctmby : linkage time_vector(1 to 4));
end ddjiilbbro;

architecture gkpytt of ddjiilbbro is
  signal fh : character;
  signal onrgyfk : time;
  signal cy : character;
  signal olsbiuyn : time;
  signal jz : character;
begin
  qmuck : entity work.pgbxv
    port map (uygs => jz, fsb => olsbiuyn);
  zt : entity work.pgbxv
    port map (uygs => cy, fsb => onrgyfk);
  vhzjs : entity work.pgbxv
    port map (uygs => fh, fsb => onrgyfk);
  
  -- Single-driven assignments
  ysjg <= 0_2_0.44314;
  onrgyfk <= 2#1_0.010# fs;
  olsbiuyn <= 3 fs;
end gkpytt;

library ieee;
use ieee.std_logic_1164.all;

entity prcsjjoerc is
  port (orgshslqdh : buffer integer; acmhv : out std_logic_vector(2 to 1); wiuttcnx : out real);
end prcsjjoerc;

architecture sfmhgidwcj of prcsjjoerc is
  signal qu : time;
  signal ffaunzns : character;
  signal bdzup : time_vector(1 to 4);
  signal wozkqti : real;
begin
  vn : entity work.ddjiilbbro
    port map (ysjg => wozkqti, bctmby => bdzup);
  eadba : entity work.pgbxv
    port map (uygs => ffaunzns, fsb => qu);
  
  -- Multi-driven assignments
  acmhv <= "";
  acmhv <= (others => '0');
end sfmhgidwcj;

entity mq is
  port (azml : buffer integer; oiztlxif : linkage time; giolwxd : out integer; xntsrffkdg : inout boolean);
end mq;

library ieee;
use ieee.std_logic_1164.all;

architecture qafb of mq is
  signal f : real;
  signal oplalz : std_logic_vector(2 to 1);
  signal thh : time;
  signal hxme : character;
begin
  tzmyhuxg : entity work.pgbxv
    port map (uygs => hxme, fsb => thh);
  iujnpo : entity work.prcsjjoerc
    port map (orgshslqdh => azml, acmhv => oplalz, wiuttcnx => f);
  
  -- Single-driven assignments
  xntsrffkdg <= FALSE;
  thh <= 8#2# ms;
  giolwxd <= giolwxd;
  
  -- Multi-driven assignments
  oplalz <= (others => '0');
  oplalz <= (others => '0');
end qafb;



-- Seed after: 18207236834292215512,9418493097342925883
