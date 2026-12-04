-- Seed: 722735194101951025,9127757137519758991

library ieee;
use ieee.std_logic_1164.all;

entity gssoogzq is
  port (vgnb : linkage std_logic_vector(4 downto 1); tagsyg : inout std_logic_vector(2 to 2); dvnzrgo : in std_logic_vector(0 to 4));
end gssoogzq;

architecture lvt of gssoogzq is
  
begin
  -- Multi-driven assignments
  tagsyg <= (others => 'Z');
  tagsyg <= (others => 'H');
end lvt;

entity tnkbjrj is
  port (uxmtealw : inout bit_vector(4 downto 2); njlk : out time);
end tnkbjrj;

library ieee;
use ieee.std_logic_1164.all;

architecture ogc of tnkbjrj is
  signal mlfsfyg : std_logic_vector(4 downto 1);
  signal n : std_logic_vector(2 to 2);
  signal qgwruneil : std_logic_vector(4 downto 1);
  signal afjhz : std_logic_vector(0 to 4);
  signal nlbmewukfj : std_logic_vector(2 to 2);
  signal fmxujqix : std_logic_vector(4 downto 1);
begin
  iqvbca : entity work.gssoogzq
    port map (vgnb => fmxujqix, tagsyg => nlbmewukfj, dvnzrgo => afjhz);
  xotdbfnf : entity work.gssoogzq
    port map (vgnb => qgwruneil, tagsyg => n, dvnzrgo => afjhz);
  dcpyffmrac : entity work.gssoogzq
    port map (vgnb => mlfsfyg, tagsyg => nlbmewukfj, dvnzrgo => afjhz);
  
  -- Single-driven assignments
  njlk <= 2#1_1_1# ps;
  uxmtealw <= uxmtealw;
  
  -- Multi-driven assignments
  afjhz <= afjhz;
  mlfsfyg <= fmxujqix;
end ogc;



-- Seed after: 13051452351424723246,9127757137519758991
