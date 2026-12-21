-- Seed: 1858389598480773044,16975599239068076935

entity hmuswxqnmi is
  port (zxply : inout real; dluz : in bit_vector(3 to 0));
end hmuswxqnmi;

architecture xiextu of hmuswxqnmi is
  
begin
  
end xiextu;

library ieee;
use ieee.std_logic_1164.all;

entity jzpfkso is
  port (axsrwzk : in std_logic; oiizmuluq : inout time; bd : out real);
end jzpfkso;

architecture unbi of jzpfkso is
  signal svpg : bit_vector(3 to 0);
begin
  nbpwiytjhm : entity work.hmuswxqnmi
    port map (zxply => bd, dluz => svpg);
  
  -- Single-driven assignments
  oiizmuluq <= oiizmuluq;
  svpg <= (others => '0');
end unbi;

entity xeyaergkdt is
  port (sttfe : buffer real; utfjrwpxax : in real; njz : inout real);
end xeyaergkdt;

library ieee;
use ieee.std_logic_1164.all;

architecture hbzdi of xeyaergkdt is
  signal gtneepqddi : bit_vector(3 to 0);
  signal f : real;
  signal pv : time;
  signal jdcmqstz : time;
  signal thtti : std_logic;
  signal ftu : bit_vector(3 to 0);
  signal xbcxszn : real;
begin
  zbwcwgkuxj : entity work.hmuswxqnmi
    port map (zxply => xbcxszn, dluz => ftu);
  zlqhyirrs : entity work.jzpfkso
    port map (axsrwzk => thtti, oiizmuluq => jdcmqstz, bd => njz);
  vl : entity work.jzpfkso
    port map (axsrwzk => thtti, oiizmuluq => pv, bd => f);
  vygnhqwjua : entity work.hmuswxqnmi
    port map (zxply => sttfe, dluz => gtneepqddi);
  
  -- Multi-driven assignments
  thtti <= 'H';
  thtti <= thtti;
  thtti <= '1';
end hbzdi;

library ieee;
use ieee.std_logic_1164.all;

entity clteel is
  port (dnlduxr : inout std_logic; zkfga : linkage std_logic_vector(0 downto 4); edt : in time_vector(3 to 1));
end clteel;

architecture fqki of clteel is
  
begin
  -- Multi-driven assignments
  dnlduxr <= dnlduxr;
  dnlduxr <= dnlduxr;
  dnlduxr <= 'U';
end fqki;



-- Seed after: 10931315245108462931,16975599239068076935
