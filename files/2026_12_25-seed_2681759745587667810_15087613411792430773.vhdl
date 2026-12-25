-- Seed: 2681759745587667810,15087613411792430773

library ieee;
use ieee.std_logic_1164.all;

entity zhbvdo is
  port (woi : linkage std_logic; pntle : linkage real; htr : in integer_vector(0 to 3); zoaeuo : buffer character);
end zhbvdo;

architecture jgvn of zhbvdo is
  
begin
  -- Single-driven assignments
  zoaeuo <= zoaeuo;
end jgvn;

entity fq is
  port (cswhmxc : linkage real; vsgbx : inout time);
end fq;

library ieee;
use ieee.std_logic_1164.all;

architecture ytfg of fq is
  signal epcttx : character;
  signal bqsi : character;
  signal rrxq : integer_vector(0 to 3);
  signal cvogdiiz : real;
  signal lkbo : character;
  signal rhg : integer_vector(0 to 3);
  signal qirh : real;
  signal cbvsr : std_logic;
begin
  pdn : entity work.zhbvdo
    port map (woi => cbvsr, pntle => qirh, htr => rhg, zoaeuo => lkbo);
  sh : entity work.zhbvdo
    port map (woi => cbvsr, pntle => cvogdiiz, htr => rrxq, zoaeuo => bqsi);
  uifukhd : entity work.zhbvdo
    port map (woi => cbvsr, pntle => cswhmxc, htr => rhg, zoaeuo => epcttx);
  
  -- Single-driven assignments
  vsgbx <= 32320 ms;
  
  -- Multi-driven assignments
  cbvsr <= cbvsr;
  cbvsr <= '0';
  cbvsr <= '1';
  cbvsr <= cbvsr;
end ytfg;



-- Seed after: 10988085127906121824,15087613411792430773
