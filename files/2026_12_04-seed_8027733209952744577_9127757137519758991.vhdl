-- Seed: 8027733209952744577,9127757137519758991

library ieee;
use ieee.std_logic_1164.all;

entity vmrdxb is
  port (iwrn : out std_logic; xh : inout time);
end vmrdxb;

architecture uo of vmrdxb is
  
begin
  -- Single-driven assignments
  xh <= 16#5AE.8_2_A_F_C# us;
end uo;

entity eyretsjyk is
  port (jklsfa : in integer_vector(1 downto 1));
end eyretsjyk;

library ieee;
use ieee.std_logic_1164.all;

architecture sjmghufm of eyretsjyk is
  signal xfq : time;
  signal lxvew : std_logic;
  signal j : time;
  signal vvcbq : std_logic;
begin
  kiwgoerv : entity work.vmrdxb
    port map (iwrn => vvcbq, xh => j);
  bwzpftkdxe : entity work.vmrdxb
    port map (iwrn => lxvew, xh => xfq);
  
  -- Multi-driven assignments
  lxvew <= vvcbq;
  vvcbq <= vvcbq;
  lxvew <= 'L';
end sjmghufm;

library ieee;
use ieee.std_logic_1164.all;

entity vspoktcngr is
  port (jridtvkpd : out std_logic_vector(1 to 2); wszwt : out std_logic_vector(2 downto 3));
end vspoktcngr;

library ieee;
use ieee.std_logic_1164.all;

architecture c of vspoktcngr is
  signal xzu : time;
  signal vga : std_logic;
  signal hyowhrj : time;
  signal gkfmmcvakr : std_logic;
  signal eajcegesqu : time;
  signal ssonie : std_logic;
begin
  iaaufcrnn : entity work.vmrdxb
    port map (iwrn => ssonie, xh => eajcegesqu);
  ehxhqh : entity work.vmrdxb
    port map (iwrn => gkfmmcvakr, xh => hyowhrj);
  jmarsaan : entity work.vmrdxb
    port map (iwrn => vga, xh => xzu);
  
  -- Multi-driven assignments
  vga <= 'W';
  gkfmmcvakr <= ssonie;
end c;



-- Seed after: 12371893236828262532,9127757137519758991
