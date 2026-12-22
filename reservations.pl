check_staff(Day, Time, Reservations):-
    staff(Day, StaffCount),
    valid_res(Day, Time, Reservations, GroupCount),
    StaffCount >= GroupCount.

valid_res(_, _, [], 0).
valid_res(Day, Time, [res(Day, Time, _, _)|T], GroupCount):-
    valid_res(Day, Time, T, GroupCount1),
    GroupCount is GroupCount1 + 1.

valid_res(Day1, Time1, [res(Day2, Time2, _, _)|T], GroupCount):-
    (Day1 \= Day2;
    Time1 \= Time2),
    valid_res(Day1, Time1, T, GroupCount).

schedule_all_reservations(Days, Schedule):-
    nonvar(Schedule),
    !,
    valid_schedule(Days, Schedule).
schedule_all_reservations(Days, Schedule):-
    generate_schedule(Days, Schedule).

valid_schedule(Days, Schedule) :-
    findall(Group, group(Group, _, _), Groups),
    check_all_groups_exist(Groups, Schedule),
    check_each_reservation(Days, Schedule),
    check_no_duplicates(Schedule),
    check_all_staff(Schedule).

check_all_groups_exist([], _).
check_all_groups_exist([G|Rest], Schedule) :-
    member(res(_, _, G, _), Schedule),
    check_all_groups_exist(Rest, Schedule).

check_each_reservation(_, []).
check_each_reservation(Days,[res(Day, Time, Group, Table)|Rest]) :-
    member(Day, Days),
    group(Group, Size, Time),
    tables(Tables),
    member(t(Table, Cap), Tables),
    Cap >= Size,
    check_each_reservation(Days, Rest).

check_no_duplicates([]).
check_no_duplicates([res(Day, Time, _, Table)|Rest]) :-
    \+ member(res(Day, Time, _, Table), Rest),
    check_no_duplicates(Rest).

check_all_staff([]).
check_all_staff([res(Day, Time, _, _)|Rest]) :-
    findall(res(Day, Time, G, T), member(res(Day, Time, G, T),[res(Day, Time, _, _)|Rest]), Reservations),
    check_staff(Day, Time, Reservations),
    check_all_staff(Rest).

generate_schedule(Days, Schedule):-
    findall(Size-GroupName,group(GroupName, Size, _),Pairs),
    sort(Pairs, SortedPairs),
    reverse(SortedPairs, Reversed),
    extract_groups(Reversed, Groups),
    tables(Tables),
    create_possibilities(Days, Tables, Possibilities),
    assign_all(Groups, [], Possibilities, Schedule).

extract_groups([], []).
extract_groups([_-G|T], [G|Rest]) :-
    extract_groups(T, Rest).

create_possibilities([], _, []).
create_possibilities([Day|T], Tables, Possibilities):-
    addT(Tables, Day, morning, MorningTables),
    addT(Tables, Day, evening, EveningTables),
    append(MorningTables, EveningTables, TempPossibilities),
    create_possibilities(T, Tables, Rest),
    append(TempPossibilities, Rest, Possibilities).

addT([], _, _, []).
addT([t(TableName, Cap)|T], Day, Time, [(Day, Time, t(TableName, Cap))|Rest]) :-
    addT(T, Day, Time, Rest).

assign_all([], Acc, _, Schedule):- 
    permutation(Acc, Schedule).
assign_all([Group|RestGroups], Acc,ListPossib ,Schedule) :-
    group(Group, Size, Time),
    member((Day,Time,t(TableName, Cap)), ListPossib),
    Cap >= Size,
    check_staff(Day, Time, [res(Day, Time, Group, TableName)|Acc]),
    delete(ListPossib,(Day,Time,t(TableName, Cap)),NewListPossib),
    assign_all(RestGroups, [res(Day, Time, Group, TableName)|Acc], NewListPossib, Schedule).

group_ingredients(GroupName, Ingredients):-
   order(GroupName, DishNames),
   get_all_needed_ingredients(DishNames, Ingredients).

get_all_needed_ingredients([], []).
get_all_needed_ingredients([H|T], Ingredients):-
    recipe(H, DishIngredients),
    get_all_needed_ingredients(T, RestIngredients),
    append(DishIngredients, RestIngredients, Ingredients).

get_unique_days(Reservations, UniqueDays) :-
    setof(Day, G^T^L^member(res(Day, G, T, L), Reservations), UniqueDays).

build_all_days([], _, []).
build_all_days([Day | RestDays],Reservations,[(Day, PermutedIngredients) | RestIngredients]) :-
    ingredients_for_day(Day, Reservations, Ingredients),
    permutation(Ingredients, PermutedIngredients),
    build_all_days(RestDays,Reservations,RestIngredients).

ingredients_for_day(_, [], []).
ingredients_for_day(Day, [res(Day, _, Group, _)|Tail], Ingredients) :-
    group_ingredients(Group, GroupIngredients),
    ingredients_for_day(Day, Tail, RestIngredients),
    append(GroupIngredients, RestIngredients, Ingredients).
ingredients_for_day(Day, [res(D, _, _, _)|Tail], Ingredients) :-
    D \= Day,
    ingredients_for_day(Day, Tail, Ingredients).

collect_groups_ingredients([], []).
collect_groups_ingredients([H|T], Ingredients) :-
    group_ingredients(H, GroupIngredients),
    collect_groups_ingredients(T, RestIngredients),
    append(GroupIngredients, RestIngredients, Ingredients).


needed_ingredients(Reservations, AllIngredients) :-
    get_unique_days(Reservations, UniqueDays),
    build_all_days(UniqueDays, Reservations, AllIngredients).

write_reservations_to_csv(Filename, Schedule) :-
    open(Filename, write, Stream),
    write(Stream, "Day,Month,Time,Group,Table\n"),
    write_schedule(Stream, Schedule),
    close(Stream).

write_schedule(_, []).
write_schedule(Stream, [res(day(Day, Month), Time, Group, Table)|Rest]) :-
    write(Stream, Day), write(Stream, ","),
    write(Stream, Month), write(Stream, ","),
    write(Stream, Time), write(Stream, ","),
    write(Stream, Group), write(Stream, ","),
    write(Stream, Table), 
    nl(Stream),
    write_schedule(Stream, Rest).

write_ingredients_to_csv(Filename, AllIngredients) :-
    open(Filename, write, Stream),
    write(Stream, "Day,Month,Ingredients\n"),
    write_ingredients(Stream, AllIngredients),
    close(Stream).

write_ingredients(_, []).
write_ingredients(Stream, [(day(Day, Month), Ingredients)|Rest]) :-
    write(Stream, Day), write(Stream, ","),
    write(Stream, Month), write(Stream, ","),
    write_ingredients_list(Stream, Ingredients),
    nl(Stream),
    write_ingredients(Stream, Rest).

write_ingredients_list(_, []).
write_ingredients_list(Stream, [H]) :-
    write(Stream, H), !.
write_ingredients_list(Stream, [H|T]) :-
    write(Stream, H),
    write(Stream, ";"),
    write_ingredients_list(Stream, T).