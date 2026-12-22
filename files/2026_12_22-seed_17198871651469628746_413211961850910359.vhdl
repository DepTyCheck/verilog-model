-- Seed: 17198871651469628746,413211961850910359

library ieee;
use ieee.std_logic_1164.all;

entity yelex is
  port (qofbd : in std_logic_vector(2 to 2); nehm : inout std_logic_vector(2 downto 1));
end yelex;

architecture tdmclht of yelex is
  
begin
  -- Multi-driven assignments
  nehm <= "0W";
  nehm <= nehm;
  nehm <= nehm;
  nehm <= nehm;
end tdmclht;

entity iqbhwvleay is
  port (y : in time);
end iqbhwvleay;

library ieee;
use ieee.std_logic_1164.all;

architecture gbiu of iqbhwvleay is
  signal iqirec : std_logic_vector(2 downto 1);
  signal dl : std_logic_vector(2 downto 1);
  signal zi : std_logic_vector(2 to 2);
begin
  ryc : entity work.yelex
    port map (qofbd => zi, nehm => dl);
  vkjsy : entity work.yelex
    port map (qofbd => zi, nehm => iqirec);
  
  -- Multi-driven assignments
  dl <= "LU";
  zi <= (others => 'H');
  iqirec <= "1W";
  zi <= zi;
end gbiu;

entity xleci is
  port (iiapnxse : buffer time; ndbis : inout time; pipfcci : inout integer; fgky : buffer integer);
end xleci;

library ieee;
use ieee.std_logic_1164.all;

architecture foqzw of xleci is
  signal amjjbsf : std_logic_vector(2 downto 1);
  signal rcgn : std_logic_vector(2 to 2);
  signal gffibdt : time;
begin
  jmgwrynt : entity work.iqbhwvleay
    port map (y => gffibdt);
  s : entity work.yelex
    port map (qofbd => rcgn, nehm => amjjbsf);
  nbyynd : entity work.iqbhwvleay
    port map (y => iiapnxse);
  
  -- Multi-driven assignments
  amjjbsf <= amjjbsf;
  rcgn <= rcgn;
end foqzw;



-- Seed after: 366468547532998559,413211961850910359
