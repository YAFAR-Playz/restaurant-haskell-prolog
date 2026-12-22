# Restaurant planner in Haskell and Prolog

Two halves of running a restaurant, each written in a different style of programming.

## `supplies.hs` (Haskell)

Works backwards from the day each ingredient is needed to the day it must be ordered, then merges everything into one sorted delivery list. It also totals expenses through nested categories and finds the most popular dishes.

```
ghci supplies.hs
> summarizeAllDeliveries (map fst shopping_list)
> calculateTotalExpenses (getDeliveryExpenses it)
```

## `reservations.pl` (Prolog)

Finds a day and table for every group, so that each table is big enough and there are enough staff for each sitting. It then lists the ingredients needed per day and exports to CSV.

```
swipl example.pl reservations.pl
?- schedule_all_reservations([day(15,feb), day(16,feb)], S).
```

`example.pl` is a small made-up restaurant to try it with.

University project at the German University in Cairo.
