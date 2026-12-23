-- Seed: 15611668830827260691,4264563900916752515

entity tgzb is
  port (fghtwby : inout severity_level; ftcfamc : buffer integer_vector(0 downto 1));
end tgzb;

architecture o of tgzb is
  
begin
  -- Single-driven assignments
  ftcfamc <= (others => 0);
end o;

entity qbbtskg is
  port (gqhoafpk : buffer string(2 downto 2); espnqh : linkage severity_level);
end qbbtskg;

architecture gej of qbbtskg is
  signal yp : integer_vector(0 downto 1);
  signal sbnl : severity_level;
  signal vlwzmnebm : integer_vector(0 downto 1);
  signal vhrx : severity_level;
  signal wix : integer_vector(0 downto 1);
  signal tsza : severity_level;
begin
  rhtrqchyva : entity work.tgzb
    port map (fghtwby => tsza, ftcfamc => wix);
  fpmm : entity work.tgzb
    port map (fghtwby => vhrx, ftcfamc => vlwzmnebm);
  jgfuhmcf : entity work.tgzb
    port map (fghtwby => sbnl, ftcfamc => yp);
  
  -- Single-driven assignments
  gqhoafpk <= "g";
end gej;



-- Seed after: 3370403311011205704,4264563900916752515
