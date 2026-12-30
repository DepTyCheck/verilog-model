-- Seed: 8024058306970314665,10066901863146277547

library ieee;
use ieee.std_logic_1164.all;

entity e is
  port (vazprlw : buffer std_logic_vector(1 downto 1));
end e;

architecture cmyi of e is
  
begin
  -- Multi-driven assignments
  vazprlw <= (others => 'L');
  vazprlw <= "0";
end cmyi;

entity qhbep is
  port (nofr : in real_vector(1 to 4));
end qhbep;

library ieee;
use ieee.std_logic_1164.all;

architecture dtqgef of qhbep is
  signal calue : std_logic_vector(1 downto 1);
begin
  dfyn : entity work.e
    port map (vazprlw => calue);
  
  -- Multi-driven assignments
  calue <= (others => '-');
  calue <= calue;
end dtqgef;

entity adpi is
  port (ytfbww : in real_vector(0 downto 3); msdddi : out boolean_vector(1 downto 1));
end adpi;

architecture dract of adpi is
  
begin
  -- Single-driven assignments
  msdddi <= (others => FALSE);
end dract;



-- Seed after: 131363956672665289,10066901863146277547
