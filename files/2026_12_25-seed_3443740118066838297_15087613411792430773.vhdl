-- Seed: 3443740118066838297,15087613411792430773

library ieee;
use ieee.std_logic_1164.all;

entity nxnadenbqc is
  port (napl : out std_logic_vector(4 to 2); z : out real);
end nxnadenbqc;

architecture v of nxnadenbqc is
  
begin
  -- Multi-driven assignments
  napl <= (others => '0');
  napl <= napl;
  napl <= (others => '0');
  napl <= napl;
end v;

library ieee;
use ieee.std_logic_1164.all;

entity d is
  port (irp : out std_logic_vector(0 to 3); widqsj : linkage time_vector(0 downto 2));
end d;

library ieee;
use ieee.std_logic_1164.all;

architecture cs of d is
  signal p : real;
  signal cn : std_logic_vector(4 to 2);
  signal pqyhwsqat : real;
  signal gjj : std_logic_vector(4 to 2);
  signal wkqrjqoax : real;
  signal f : std_logic_vector(4 to 2);
  signal pyfva : real;
  signal vk : std_logic_vector(4 to 2);
begin
  hhexznh : entity work.nxnadenbqc
    port map (napl => vk, z => pyfva);
  bc : entity work.nxnadenbqc
    port map (napl => f, z => wkqrjqoax);
  pjbnqqj : entity work.nxnadenbqc
    port map (napl => gjj, z => pqyhwsqat);
  bqotgpdbqg : entity work.nxnadenbqc
    port map (napl => cn, z => p);
  
  -- Multi-driven assignments
  vk <= cn;
  cn <= "";
  cn <= "";
end cs;



-- Seed after: 3893689727733745381,15087613411792430773
