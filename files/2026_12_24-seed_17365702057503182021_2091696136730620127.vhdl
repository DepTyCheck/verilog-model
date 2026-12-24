-- Seed: 17365702057503182021,2091696136730620127

library ieee;
use ieee.std_logic_1164.all;

entity dvfk is
  port (zbn : out real; tvgkfk : linkage time; aycco : out std_logic; bxngahcxi : buffer std_logic_vector(3 downto 2));
end dvfk;

architecture z of dvfk is
  
begin
  -- Single-driven assignments
  zbn <= zbn;
  
  -- Multi-driven assignments
  bxngahcxi <= bxngahcxi;
  bxngahcxi <= ('W', 'U');
  aycco <= aycco;
  aycco <= aycco;
end z;

library ieee;
use ieee.std_logic_1164.all;

entity yueytyk is
  port (kli : inout std_logic; wdnsp : buffer integer; exktrfr : inout integer);
end yueytyk;

library ieee;
use ieee.std_logic_1164.all;

architecture xgmodlosda of yueytyk is
  signal dhtgwi : time;
  signal crbaozzxj : real;
  signal cwaidl : std_logic;
  signal kcqoalxj : time;
  signal wtygnpshy : real;
  signal lefw : std_logic_vector(3 downto 2);
  signal dftjyuza : time;
  signal vb : real;
  signal psu : std_logic_vector(3 downto 2);
  signal ofvujj : time;
  signal y : real;
begin
  iex : entity work.dvfk
    port map (zbn => y, tvgkfk => ofvujj, aycco => kli, bxngahcxi => psu);
  iosxponmf : entity work.dvfk
    port map (zbn => vb, tvgkfk => dftjyuza, aycco => kli, bxngahcxi => lefw);
  mugudf : entity work.dvfk
    port map (zbn => wtygnpshy, tvgkfk => kcqoalxj, aycco => cwaidl, bxngahcxi => psu);
  xqvw : entity work.dvfk
    port map (zbn => crbaozzxj, tvgkfk => dhtgwi, aycco => kli, bxngahcxi => psu);
  
  -- Single-driven assignments
  exktrfr <= 3_0;
  
  -- Multi-driven assignments
  psu <= "W1";
end xgmodlosda;

library ieee;
use ieee.std_logic_1164.all;

entity hvdgh is
  port (z : linkage integer_vector(2 to 2); wnhw : linkage std_logic_vector(3 to 0));
end hvdgh;

library ieee;
use ieee.std_logic_1164.all;

architecture oi of hvdgh is
  signal bsasdak : std_logic_vector(3 downto 2);
  signal qbjfy : time;
  signal kcshdmw : real;
  signal zwvpl : integer;
  signal snspedvj : integer;
  signal rzebjdp : std_logic;
begin
  pvduny : entity work.yueytyk
    port map (kli => rzebjdp, wdnsp => snspedvj, exktrfr => zwvpl);
  i : entity work.dvfk
    port map (zbn => kcshdmw, tvgkfk => qbjfy, aycco => rzebjdp, bxngahcxi => bsasdak);
  
  -- Multi-driven assignments
  rzebjdp <= rzebjdp;
  bsasdak <= ('L', 'X');
  rzebjdp <= 'L';
  rzebjdp <= 'U';
end oi;



-- Seed after: 912655817325301166,2091696136730620127
