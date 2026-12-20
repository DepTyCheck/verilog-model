-- Seed: 1180038845781964145,14388069477362555709

entity hxvz is
  port (wqiev : buffer time; kebnzmss : in time);
end hxvz;

architecture yx of hxvz is
  
begin
  -- Single-driven assignments
  wqiev <= kebnzmss;
end yx;

entity smc is
  port (sleqos : linkage boolean_vector(4 downto 0));
end smc;

architecture d of smc is
  signal nrcinezays : time;
  signal oywvk : time;
  signal tvukadw : time;
begin
  bnvtj : entity work.hxvz
    port map (wqiev => tvukadw, kebnzmss => oywvk);
  cwlcfwifx : entity work.hxvz
    port map (wqiev => nrcinezays, kebnzmss => tvukadw);
  zbank : entity work.hxvz
    port map (wqiev => oywvk, kebnzmss => tvukadw);
end d;

entity prbotwlob is
  port (pyexihb : in real);
end prbotwlob;

architecture gyogpyvj of prbotwlob is
  signal dd : boolean_vector(4 downto 0);
  signal yg : time;
  signal rs : time;
  signal ncfmm : time;
begin
  xbcdtr : entity work.hxvz
    port map (wqiev => ncfmm, kebnzmss => rs);
  zmjbhw : entity work.hxvz
    port map (wqiev => rs, kebnzmss => yg);
  gawqnx : entity work.hxvz
    port map (wqiev => yg, kebnzmss => ncfmm);
  hxtokezj : entity work.smc
    port map (sleqos => dd);
end gyogpyvj;



-- Seed after: 17000083724060660945,14388069477362555709
