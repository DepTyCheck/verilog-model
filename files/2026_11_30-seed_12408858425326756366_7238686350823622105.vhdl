-- Seed: 12408858425326756366,7238686350823622105

entity xgdpg is
  port (ttdoanjrf : buffer integer; psdyeu : out real_vector(4 to 3));
end xgdpg;

architecture rrhhjy of xgdpg is
  
begin
  -- Single-driven assignments
  psdyeu <= (others => 0.0);
end rrhhjy;

library ieee;
use ieee.std_logic_1164.all;

entity zysablrth is
  port (zntpzzvik : buffer boolean_vector(4 downto 2); xwteoyow : linkage std_logic_vector(0 downto 2); icrece : linkage std_logic_vector(3 to 3));
end zysablrth;

architecture siajgf of zysablrth is
  signal vxxxoukn : real_vector(4 to 3);
  signal zcfjgd : integer;
  signal ryajnbvboq : real_vector(4 to 3);
  signal zfvcoy : integer;
begin
  ihujekqgfr : entity work.xgdpg
    port map (ttdoanjrf => zfvcoy, psdyeu => ryajnbvboq);
  thv : entity work.xgdpg
    port map (ttdoanjrf => zcfjgd, psdyeu => vxxxoukn);
  
  -- Single-driven assignments
  zntpzzvik <= (FALSE, FALSE, FALSE);
end siajgf;

entity apyzgm is
  port (a : in integer; dhiidpfki : in bit_vector(3 to 2));
end apyzgm;

library ieee;
use ieee.std_logic_1164.all;

architecture nv of apyzgm is
  signal oi : real_vector(4 to 3);
  signal aeyqjsq : integer;
  signal xphwim : std_logic_vector(3 to 3);
  signal e : std_logic_vector(0 downto 2);
  signal inenxyt : boolean_vector(4 downto 2);
  signal pcgvit : real_vector(4 to 3);
  signal upuwpnlr : integer;
  signal h : real_vector(4 to 3);
  signal cn : integer;
begin
  kvkte : entity work.xgdpg
    port map (ttdoanjrf => cn, psdyeu => h);
  hfgtosjy : entity work.xgdpg
    port map (ttdoanjrf => upuwpnlr, psdyeu => pcgvit);
  sahwvkbgpk : entity work.zysablrth
    port map (zntpzzvik => inenxyt, xwteoyow => e, icrece => xphwim);
  azregvofwq : entity work.xgdpg
    port map (ttdoanjrf => aeyqjsq, psdyeu => oi);
  
  -- Multi-driven assignments
  xphwim <= xphwim;
  e <= "";
  e <= e;
end nv;

library ieee;
use ieee.std_logic_1164.all;

entity si is
  port (pzlzi : linkage std_logic_vector(0 downto 0); txrz : in std_logic_vector(2 to 4); k : buffer integer);
end si;

library ieee;
use ieee.std_logic_1164.all;

architecture bhvhx of si is
  signal uczlif : real_vector(4 to 3);
  signal dqdlokxs : integer;
  signal a : bit_vector(3 to 2);
  signal br : integer;
  signal ywromf : std_logic_vector(3 to 3);
  signal zys : std_logic_vector(0 downto 2);
  signal vkfctfm : boolean_vector(4 downto 2);
  signal xqvgqvpi : bit_vector(3 to 2);
begin
  vrzzsqrl : entity work.apyzgm
    port map (a => k, dhiidpfki => xqvgqvpi);
  mjleabp : entity work.zysablrth
    port map (zntpzzvik => vkfctfm, xwteoyow => zys, icrece => ywromf);
  css : entity work.apyzgm
    port map (a => br, dhiidpfki => a);
  ulethid : entity work.xgdpg
    port map (ttdoanjrf => dqdlokxs, psdyeu => uczlif);
  
  -- Single-driven assignments
  k <= k;
end bhvhx;



-- Seed after: 12681940521552046723,7238686350823622105
