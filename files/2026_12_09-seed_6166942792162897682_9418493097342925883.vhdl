-- Seed: 6166942792162897682,9418493097342925883

library ieee;
use ieee.std_logic_1164.all;

entity q is
  port (yv : inout std_logic_vector(3 to 3); utvmhrpw : linkage std_logic; qnxc : out integer; qzorxj : out std_logic);
end q;

architecture sdyicqur of q is
  
begin
  -- Single-driven assignments
  qnxc <= 1104;
  
  -- Multi-driven assignments
  qzorxj <= 'H';
end sdyicqur;

entity cbweva is
  port (iuwoyhni : inout real);
end cbweva;

library ieee;
use ieee.std_logic_1164.all;

architecture gkseep of cbweva is
  signal mxmariqk : std_logic;
  signal umnu : integer;
  signal jp : std_logic;
  signal slpx : std_logic_vector(3 to 3);
begin
  uffjkoxf : entity work.q
    port map (yv => slpx, utvmhrpw => jp, qnxc => umnu, qzorxj => mxmariqk);
  
  -- Single-driven assignments
  iuwoyhni <= 2342.4;
  
  -- Multi-driven assignments
  mxmariqk <= jp;
  mxmariqk <= jp;
  slpx <= (others => '1');
  jp <= jp;
end gkseep;

library ieee;
use ieee.std_logic_1164.all;

entity cpl is
  port (ongkj : buffer integer; stunoqbsy : in std_logic_vector(2 downto 4); xczelyqt : linkage time);
end cpl;

library ieee;
use ieee.std_logic_1164.all;

architecture wxsjb of cpl is
  signal ahqgtpet : integer;
  signal ket : std_logic;
  signal hi : integer;
  signal ueqgwi : std_logic;
  signal gugoyldaxk : std_logic_vector(3 to 3);
begin
  yhiol : entity work.q
    port map (yv => gugoyldaxk, utvmhrpw => ueqgwi, qnxc => hi, qzorxj => ket);
  ao : entity work.q
    port map (yv => gugoyldaxk, utvmhrpw => ket, qnxc => ahqgtpet, qzorxj => ueqgwi);
  
  -- Single-driven assignments
  ongkj <= 8#3#;
end wxsjb;

library ieee;
use ieee.std_logic_1164.all;

entity iidgst is
  port (xfag : buffer std_logic; hrlm : linkage std_logic);
end iidgst;

library ieee;
use ieee.std_logic_1164.all;

architecture lfum of iidgst is
  signal dcz : std_logic;
  signal pjyzupj : integer;
  signal p : std_logic;
  signal hlmxqeqxc : std_logic_vector(3 to 3);
  signal torvm : time;
  signal ip : std_logic_vector(2 downto 4);
  signal jomjprxn : integer;
  signal vnagph : std_logic;
  signal kpqr : integer;
  signal cpcrnnwt : std_logic_vector(3 to 3);
  signal hiitjemowo : real;
begin
  zydebrqvp : entity work.cbweva
    port map (iuwoyhni => hiitjemowo);
  xjycmpqpe : entity work.q
    port map (yv => cpcrnnwt, utvmhrpw => hrlm, qnxc => kpqr, qzorxj => vnagph);
  s : entity work.cpl
    port map (ongkj => jomjprxn, stunoqbsy => ip, xczelyqt => torvm);
  hemrp : entity work.q
    port map (yv => hlmxqeqxc, utvmhrpw => p, qnxc => pjyzupj, qzorxj => dcz);
  
  -- Multi-driven assignments
  vnagph <= 'W';
  xfag <= dcz;
  vnagph <= 'U';
  xfag <= vnagph;
end lfum;



-- Seed after: 1991460430133698272,9418493097342925883
