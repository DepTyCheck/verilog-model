-- Seed: 11478731135325852247,4264563900916752515

library ieee;
use ieee.std_logic_1164.all;

entity qh is
  port (jtvb : buffer std_logic_vector(2 downto 0); uqrfga : in real_vector(3 to 1); kcvkfblfr : buffer real_vector(1 downto 3));
end qh;

architecture gbehopzpw of qh is
  
begin
  -- Multi-driven assignments
  jtvb <= "110";
end gbehopzpw;

entity iavf is
  port (paqstdbf : buffer real; cmrcpyaec : buffer real; fesfkydaof : linkage bit);
end iavf;

library ieee;
use ieee.std_logic_1164.all;

architecture mmdgwwavh of iavf is
  signal rzukoh : real_vector(1 downto 3);
  signal xunwhgad : real_vector(3 to 1);
  signal us : std_logic_vector(2 downto 0);
  signal wzmquhor : real_vector(3 to 1);
  signal hm : std_logic_vector(2 downto 0);
begin
  cncpuuc : entity work.qh
    port map (jtvb => hm, uqrfga => wzmquhor, kcvkfblfr => wzmquhor);
  njiiuams : entity work.qh
    port map (jtvb => us, uqrfga => wzmquhor, kcvkfblfr => xunwhgad);
  sepas : entity work.qh
    port map (jtvb => hm, uqrfga => xunwhgad, kcvkfblfr => rzukoh);
  
  -- Single-driven assignments
  cmrcpyaec <= 8#66.2164#;
  paqstdbf <= 8#2.3_3_7_7#;
  
  -- Multi-driven assignments
  hm <= ('L', 'U', 'X');
  us <= hm;
  us <= hm;
end mmdgwwavh;



-- Seed after: 7252237780486884189,4264563900916752515
