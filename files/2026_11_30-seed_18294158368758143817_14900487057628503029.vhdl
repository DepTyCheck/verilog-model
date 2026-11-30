-- Seed: 18294158368758143817,14900487057628503029

entity hgaokam is
  port (encgxsay : out string(2 downto 4));
end hgaokam;

architecture qbiarkuys of hgaokam is
  
begin
  -- Single-driven assignments
  encgxsay <= "";
end qbiarkuys;

entity ilsvcsih is
  port (jaslu : in time; jibkllpaw : buffer real_vector(3 to 3); rvcfz : in time);
end ilsvcsih;

architecture sqflrgc of ilsvcsih is
  signal phpbn : string(2 downto 4);
  signal uvquaxm : string(2 downto 4);
  signal vhmspcjqh : string(2 downto 4);
  signal gapj : string(2 downto 4);
begin
  ttcovyrh : entity work.hgaokam
    port map (encgxsay => gapj);
  klcgfyu : entity work.hgaokam
    port map (encgxsay => vhmspcjqh);
  dhnowjbhf : entity work.hgaokam
    port map (encgxsay => uvquaxm);
  s : entity work.hgaokam
    port map (encgxsay => phpbn);
end sqflrgc;



-- Seed after: 5189114037159556631,14900487057628503029
