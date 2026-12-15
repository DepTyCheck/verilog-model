-- Seed: 12544164944445243501,5055548114047852695

library ieee;
use ieee.std_logic_1164.all;

entity yktvm is
  port (jbpxrpmffy : linkage std_logic; zvybrmsssd : linkage std_logic_vector(0 to 4));
end yktvm;

architecture wtkw of yktvm is
  
begin
  
end wtkw;

library ieee;
use ieee.std_logic_1164.all;

entity o is
  port (cli : inout std_logic_vector(4 downto 2); wnjvnnz : linkage integer);
end o;

library ieee;
use ieee.std_logic_1164.all;

architecture pxbo of o is
  signal nw : std_logic_vector(0 to 4);
  signal gq : std_logic_vector(0 to 4);
  signal vlpijaqek : std_logic_vector(0 to 4);
  signal itmmzsp : std_logic;
begin
  vapogej : entity work.yktvm
    port map (jbpxrpmffy => itmmzsp, zvybrmsssd => vlpijaqek);
  lfazk : entity work.yktvm
    port map (jbpxrpmffy => itmmzsp, zvybrmsssd => gq);
  nhquz : entity work.yktvm
    port map (jbpxrpmffy => itmmzsp, zvybrmsssd => nw);
  
  -- Multi-driven assignments
  cli <= cli;
  cli <= "Z1H";
  cli <= "ULU";
end pxbo;

library ieee;
use ieee.std_logic_1164.all;

entity ryhwjaur is
  port (fablpdjor : out std_logic; cgv : linkage integer);
end ryhwjaur;

library ieee;
use ieee.std_logic_1164.all;

architecture d of ryhwjaur is
  signal zeynrfj : std_logic;
  signal tijhqu : std_logic;
  signal brwukh : std_logic_vector(0 to 4);
  signal easnbtbvx : std_logic;
  signal usbqvv : std_logic_vector(0 to 4);
  signal cwqpmstyo : std_logic;
begin
  cwzehq : entity work.yktvm
    port map (jbpxrpmffy => cwqpmstyo, zvybrmsssd => usbqvv);
  mkzzahj : entity work.yktvm
    port map (jbpxrpmffy => easnbtbvx, zvybrmsssd => brwukh);
  jduyqnoy : entity work.yktvm
    port map (jbpxrpmffy => tijhqu, zvybrmsssd => usbqvv);
  fezrnml : entity work.yktvm
    port map (jbpxrpmffy => zeynrfj, zvybrmsssd => usbqvv);
  
  -- Multi-driven assignments
  fablpdjor <= '0';
  easnbtbvx <= '-';
  fablpdjor <= 'H';
  usbqvv <= usbqvv;
end d;



-- Seed after: 13204257643400692229,5055548114047852695
