-- Seed: 1276971495302547831,15087613411792430773

library ieee;
use ieee.std_logic_1164.all;

entity tcmj is
  port (jkcfisid : inout character; ppgmibumb : inout std_logic; uqb : inout string(1 to 5));
end tcmj;

architecture llwip of tcmj is
  
begin
  -- Single-driven assignments
  uqb <= uqb;
  jkcfisid <= jkcfisid;
  
  -- Multi-driven assignments
  ppgmibumb <= '1';
  ppgmibumb <= ppgmibumb;
  ppgmibumb <= 'W';
end llwip;

entity bhy is
  port (zjgrvh : buffer real_vector(0 downto 1); wqwdvnlbz : in integer; iiysjyc : out character; ptvkkkt : out real);
end bhy;

library ieee;
use ieee.std_logic_1164.all;

architecture hqpucojxtj of bhy is
  signal lwyvhm : string(1 to 5);
  signal ahyqsrwtxv : string(1 to 5);
  signal jgpfhpra : std_logic;
  signal baoviiat : character;
  signal shnjkuori : string(1 to 5);
  signal wimta : character;
  signal yxzdhm : string(1 to 5);
  signal qfmbkbrjpg : std_logic;
  signal zpjgobgs : character;
begin
  ksxpxig : entity work.tcmj
    port map (jkcfisid => zpjgobgs, ppgmibumb => qfmbkbrjpg, uqb => yxzdhm);
  vfdp : entity work.tcmj
    port map (jkcfisid => wimta, ppgmibumb => qfmbkbrjpg, uqb => shnjkuori);
  vg : entity work.tcmj
    port map (jkcfisid => baoviiat, ppgmibumb => jgpfhpra, uqb => ahyqsrwtxv);
  ybdom : entity work.tcmj
    port map (jkcfisid => iiysjyc, ppgmibumb => qfmbkbrjpg, uqb => lwyvhm);
  
  -- Multi-driven assignments
  jgpfhpra <= qfmbkbrjpg;
  qfmbkbrjpg <= qfmbkbrjpg;
  qfmbkbrjpg <= qfmbkbrjpg;
  jgpfhpra <= '1';
end hqpucojxtj;



-- Seed after: 11399591583065726125,15087613411792430773
