-- Seed: 17131399281286110546,18332943743717102771

library ieee;
use ieee.std_logic_1164.all;

entity nx is
  port (xcrmdqmxyd : in boolean_vector(3 downto 0); piilkzu : in std_logic_vector(2 downto 4));
end nx;

architecture tgi of nx is
  
begin
  
end tgi;

entity tlirirk is
  port (xexbmt : in bit);
end tlirirk;

library ieee;
use ieee.std_logic_1164.all;

architecture iybtqd of tlirirk is
  signal i : boolean_vector(3 downto 0);
  signal ppg : boolean_vector(3 downto 0);
  signal cznwg : std_logic_vector(2 downto 4);
  signal qo : boolean_vector(3 downto 0);
begin
  mxbylvc : entity work.nx
    port map (xcrmdqmxyd => qo, piilkzu => cznwg);
  mckts : entity work.nx
    port map (xcrmdqmxyd => ppg, piilkzu => cznwg);
  mbzzswgnaq : entity work.nx
    port map (xcrmdqmxyd => i, piilkzu => cznwg);
  
  -- Single-driven assignments
  qo <= (TRUE, TRUE, FALSE, FALSE);
  i <= (TRUE, FALSE, TRUE, TRUE);
  ppg <= (FALSE, TRUE, FALSE, FALSE);
  
  -- Multi-driven assignments
  cznwg <= cznwg;
end iybtqd;

entity cnhes is
  port (r : in boolean; hgxgddyi : inout severity_level; kksizfy : buffer time; oy : linkage boolean);
end cnhes;

library ieee;
use ieee.std_logic_1164.all;

architecture rhagsmwlow of cnhes is
  signal gbmbyhmx : std_logic_vector(2 downto 4);
  signal ftptsrytab : boolean_vector(3 downto 0);
  signal ptn : std_logic_vector(2 downto 4);
  signal ugbxbeouy : boolean_vector(3 downto 0);
  signal igcsda : bit;
begin
  ldjcxbs : entity work.tlirirk
    port map (xexbmt => igcsda);
  bxp : entity work.nx
    port map (xcrmdqmxyd => ugbxbeouy, piilkzu => ptn);
  n : entity work.nx
    port map (xcrmdqmxyd => ugbxbeouy, piilkzu => ptn);
  p : entity work.nx
    port map (xcrmdqmxyd => ftptsrytab, piilkzu => gbmbyhmx);
  
  -- Single-driven assignments
  hgxgddyi <= hgxgddyi;
  ftptsrytab <= (FALSE, TRUE, FALSE, FALSE);
  igcsda <= igcsda;
  kksizfy <= kksizfy;
  
  -- Multi-driven assignments
  ptn <= (others => '0');
  gbmbyhmx <= ptn;
  ptn <= "";
  ptn <= "";
end rhagsmwlow;



-- Seed after: 12473296078141077428,18332943743717102771
