-- Seed: 9760218710544301636,13336116871805595947

library ieee;
use ieee.std_logic_1164.all;

entity zied is
  port (boadyagxts : linkage std_logic; dkaciguss : out integer_vector(3 downto 3); komxbtnj : in bit_vector(2 downto 3));
end zied;

architecture fdy of zied is
  
begin
  -- Single-driven assignments
  dkaciguss <= (others => 2);
end fdy;

entity odnpqgfttn is
  port (gm : out time_vector(3 to 1));
end odnpqgfttn;

library ieee;
use ieee.std_logic_1164.all;

architecture ltdml of odnpqgfttn is
  signal bibvoydbsp : bit_vector(2 downto 3);
  signal xrzrtzivff : integer_vector(3 downto 3);
  signal ghn : std_logic;
begin
  ggtsbjw : entity work.zied
    port map (boadyagxts => ghn, dkaciguss => xrzrtzivff, komxbtnj => bibvoydbsp);
  
  -- Single-driven assignments
  gm <= (others => 0 ns);
  bibvoydbsp <= (others => '0');
  
  -- Multi-driven assignments
  ghn <= ghn;
end ltdml;



-- Seed after: 1155225831692153223,13336116871805595947
