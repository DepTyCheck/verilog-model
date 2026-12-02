-- Seed: 17367668313326559970,2259663154338362583

library ieee;
use ieee.std_logic_1164.all;

entity kqa is
  port (zzakwufalf : linkage std_logic; rywtct : out integer; zljutfvcg : inout integer);
end kqa;

architecture doeqmq of kqa is
  
begin
  -- Single-driven assignments
  zljutfvcg <= rywtct;
  rywtct <= zljutfvcg;
end doeqmq;

entity tnskpsim is
  port (sgs : linkage severity_level);
end tnskpsim;

library ieee;
use ieee.std_logic_1164.all;

architecture x of tnskpsim is
  signal tgkrmucnn : integer;
  signal ztmga : integer;
  signal qcdxap : integer;
  signal ahxsdrhufc : integer;
  signal hcf : std_logic;
begin
  aortbyoq : entity work.kqa
    port map (zzakwufalf => hcf, rywtct => ahxsdrhufc, zljutfvcg => qcdxap);
  qb : entity work.kqa
    port map (zzakwufalf => hcf, rywtct => ztmga, zljutfvcg => tgkrmucnn);
end x;

entity fz is
  port (cdvy : in integer; okln : in boolean);
end fz;

library ieee;
use ieee.std_logic_1164.all;

architecture fplq of fz is
  signal bhej : integer;
  signal gnnnmzw : integer;
  signal efduvqp : std_logic;
  signal ztdyspnplw : integer;
  signal hhvmyw : integer;
  signal dhyru : std_logic;
begin
  cpnmc : entity work.kqa
    port map (zzakwufalf => dhyru, rywtct => hhvmyw, zljutfvcg => ztdyspnplw);
  lcdigy : entity work.kqa
    port map (zzakwufalf => efduvqp, rywtct => gnnnmzw, zljutfvcg => bhej);
  
  -- Multi-driven assignments
  dhyru <= dhyru;
  dhyru <= dhyru;
end fplq;

entity nxp is
  port (bm : buffer real; ubh : inout integer);
end nxp;

architecture avhjxqitfv of nxp is
  signal sref : severity_level;
begin
  etmnrt : entity work.tnskpsim
    port map (sgs => sref);
  
  -- Single-driven assignments
  bm <= 3_0.0;
  ubh <= ubh;
end avhjxqitfv;



-- Seed after: 8485241237397113217,2259663154338362583
