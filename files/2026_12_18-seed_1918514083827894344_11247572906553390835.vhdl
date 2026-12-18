-- Seed: 1918514083827894344,11247572906553390835

entity ucpzvqh is
  port (z : linkage string(4 downto 4); ptbm : buffer boolean_vector(1 to 4));
end ucpzvqh;

architecture wzc of ucpzvqh is
  
begin
  -- Single-driven assignments
  ptbm <= (TRUE, FALSE, TRUE, FALSE);
end wzc;

entity rcebx is
  port (dx : linkage time_vector(3 downto 4); yro : inout real);
end rcebx;

architecture sjonefb of rcebx is
  signal jrwsjd : boolean_vector(1 to 4);
  signal eib : string(4 downto 4);
  signal mtjlebpkpd : boolean_vector(1 to 4);
  signal adleyco : string(4 downto 4);
begin
  jmsdx : entity work.ucpzvqh
    port map (z => adleyco, ptbm => mtjlebpkpd);
  jof : entity work.ucpzvqh
    port map (z => eib, ptbm => jrwsjd);
  
  -- Single-driven assignments
  yro <= 2#0_1.1010#;
end sjonefb;



-- Seed after: 8584416312690827417,11247572906553390835
