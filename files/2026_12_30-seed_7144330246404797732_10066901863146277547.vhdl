-- Seed: 7144330246404797732,10066901863146277547

entity ed is
  port (dt : in integer; feiclsf : buffer time_vector(0 downto 1));
end ed;

architecture laiuertlv of ed is
  
begin
  -- Single-driven assignments
  feiclsf <= feiclsf;
end laiuertlv;

entity a is
  port (iai : buffer real);
end a;

architecture atzimozm of a is
  signal renydpxjj : time_vector(0 downto 1);
  signal csb : integer;
  signal gitey : time_vector(0 downto 1);
  signal prxepnl : time_vector(0 downto 1);
  signal u : integer;
begin
  zqjidgp : entity work.ed
    port map (dt => u, feiclsf => prxepnl);
  pmaao : entity work.ed
    port map (dt => u, feiclsf => gitey);
  nebkh : entity work.ed
    port map (dt => csb, feiclsf => renydpxjj);
  
  -- Single-driven assignments
  iai <= 3_0.1;
  u <= 2#0_0#;
end atzimozm;



-- Seed after: 11028975493867133229,10066901863146277547
