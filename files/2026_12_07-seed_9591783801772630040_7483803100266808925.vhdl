-- Seed: 9591783801772630040,7483803100266808925

library ieee;
use ieee.std_logic_1164.all;

entity udcndncmo is
  port (bpavlgvljd : buffer std_logic_vector(0 downto 0); cs : linkage std_logic_vector(4 to 2));
end udcndncmo;

architecture us of udcndncmo is
  
begin
  
end us;

entity zkclldrpbw is
  port (dqhj : in integer; mqsmhooq : inout time_vector(0 downto 4));
end zkclldrpbw;

library ieee;
use ieee.std_logic_1164.all;

architecture oaajhjb of zkclldrpbw is
  signal uxfx : std_logic_vector(4 to 2);
  signal b : std_logic_vector(0 downto 0);
  signal rqpxumhhbt : std_logic_vector(4 to 2);
  signal rbumbyo : std_logic_vector(0 downto 0);
begin
  qrrk : entity work.udcndncmo
    port map (bpavlgvljd => rbumbyo, cs => rqpxumhhbt);
  odynrh : entity work.udcndncmo
    port map (bpavlgvljd => b, cs => rqpxumhhbt);
  fialggg : entity work.udcndncmo
    port map (bpavlgvljd => rbumbyo, cs => uxfx);
  
  -- Single-driven assignments
  mqsmhooq <= (others => 0 ns);
  
  -- Multi-driven assignments
  rqpxumhhbt <= "";
  rbumbyo <= rbumbyo;
end oaajhjb;



-- Seed after: 1221953799917996179,7483803100266808925
