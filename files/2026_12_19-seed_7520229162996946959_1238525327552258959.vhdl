-- Seed: 7520229162996946959,1238525327552258959

entity nhu is
  port (lsernpx : inout time);
end nhu;

architecture t of nhu is
  
begin
  -- Single-driven assignments
  lsernpx <= lsernpx;
end t;

library ieee;
use ieee.std_logic_1164.all;

entity s is
  port (fghktcrou : linkage std_logic_vector(4 downto 2); aaajkxwiu : buffer time);
end s;

architecture ui of s is
  signal nhwklmcbyx : time;
  signal wifnfegdbc : time;
  signal xekpxzrnq : time;
begin
  soksogvgo : entity work.nhu
    port map (lsernpx => xekpxzrnq);
  zmvnr : entity work.nhu
    port map (lsernpx => wifnfegdbc);
  jvid : entity work.nhu
    port map (lsernpx => nhwklmcbyx);
  ngyphkzjtq : entity work.nhu
    port map (lsernpx => aaajkxwiu);
end ui;



-- Seed after: 17967142270216063868,1238525327552258959
