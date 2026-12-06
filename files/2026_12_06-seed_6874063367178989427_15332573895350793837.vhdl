-- Seed: 6874063367178989427,15332573895350793837

entity qzhyulbn is
  port (fucehu : inout string(1 to 2));
end qzhyulbn;

architecture lykibu of qzhyulbn is
  
begin
  -- Single-driven assignments
  fucehu <= ('s', 'n');
end lykibu;

library ieee;
use ieee.std_logic_1164.all;

entity bmqb is
  port (kizc : out boolean_vector(2 downto 4); uqnoylnhv : out std_logic; ki : buffer time; hczhupsp : in integer);
end bmqb;

architecture bmgtumwjjk of bmqb is
  signal dzmtorxnl : string(1 to 2);
  signal ful : string(1 to 2);
  signal y : string(1 to 2);
  signal ubvgnkeh : string(1 to 2);
begin
  qqgxmaee : entity work.qzhyulbn
    port map (fucehu => ubvgnkeh);
  ugtfkc : entity work.qzhyulbn
    port map (fucehu => y);
  tncfgqfhc : entity work.qzhyulbn
    port map (fucehu => ful);
  f : entity work.qzhyulbn
    port map (fucehu => dzmtorxnl);
  
  -- Single-driven assignments
  ki <= 8#0_7_2# ms;
  kizc <= (others => TRUE);
end bmgtumwjjk;

library ieee;
use ieee.std_logic_1164.all;

entity ppqiyqnq is
  port (waw : inout std_logic_vector(0 downto 1));
end ppqiyqnq;

library ieee;
use ieee.std_logic_1164.all;

architecture l of ppqiyqnq is
  signal nytatzor : integer;
  signal fkahhoc : time;
  signal tgmbyrx : std_logic;
  signal cxnmobam : boolean_vector(2 downto 4);
  signal fy : string(1 to 2);
begin
  einpsusyf : entity work.qzhyulbn
    port map (fucehu => fy);
  fibn : entity work.bmqb
    port map (kizc => cxnmobam, uqnoylnhv => tgmbyrx, ki => fkahhoc, hczhupsp => nytatzor);
  
  -- Single-driven assignments
  nytatzor <= 2#0_1_1#;
  
  -- Multi-driven assignments
  waw <= "";
end l;



-- Seed after: 8259570381518552819,15332573895350793837
