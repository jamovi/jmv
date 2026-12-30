
const events = {
    update: function(ui) {
        this._updatingRatios = 0;
        this._refreshing = true;
        updateRatios(ui, this);
    },

    onChange_var: function(ui) {
        this._ratioOf = null;
        this._shown = null;
        updateRatios(ui, this);
    },

    onChange_ratio: function(ui) {
        updateRatios(ui, this);
    },

    onRemoteDataChanged: function(ui, data) {
        if (data.dataType !== "columns" || data.levelChanged === false)
            return;

        updateRatios(ui, this);
    }
};

const updateRatios = function(ui, context) {

    if (context._updatingRatios > 0)
        return;

    context._updatingRatios += 1;
    let columnName = ui.var.value();
    let promise = context.requestData("column", { columnName: columnName, properties: ["levels"] })
    promise.then(rData => {
        let data = [];
        let levelsRemoved = 0;
        if (rData.columnFound) {
            let levels = rData.levels;
            let filteredLevels = levels.filter((level) => {
                return ! (level.treatAsMissing || level.filtered);
            });
            levelsRemoved = levels.length - filteredLevels.length;

            let ratioOf = rememberRatios(ui, context, levels, filteredLevels);
            let ratios = filteredLevels.map((level) => ratioOf.has(level.importValue) ? ratioOf.get(level.importValue) : 1);
            let totalRatio = ratios.reduce((total, ratio) => total + ratio, 0);

            for (let i = 0; i < filteredLevels.length; i++) {
                let prop = parseFloat(Math.round((ratios[i] / totalRatio) * 1000) / 1000).toFixed(3);
                data.push({ level: filteredLevels[i].label, ratio: ratios[i], proportion: prop });
            }
        }

        ui.ratio.setValue(data);
        let msg = null;
        if (levelsRemoved > 0)
            msg = n_('Active filters have excluded one level', `Active filters have excluded {n} levels`, levelsRemoved)
        ui.ratio.setPropertyValue('infoText', msg);
        context._updatingRatios -= 1;
    });
};

// The option is a list of ratios, without the levels they're for, so which
// levels were shown last is kept, along with the ratio of each level. A level
// that's filtered out has its ratio back when it returns. Levels go by their
// importValue, which doesn't change when they're renamed.
const rememberRatios = function(ui, context, levels, filteredLevels) {

    let ratios = context.clone(ui.ratio.value(), []);
    let idsOf = (levels) => levels.map((level) => level.importValue);

    let ids = context._shown;
    if ( ! ids || ids.length !== ratios.length) {
        // these ratios weren't put there by us. there's one for each level
        // if they're from before a filter
        let unfiltered = levels.filter((level) => ! level.treatAsMissing);
        ids = idsOf(ratios.length === unfiltered.length ? unfiltered : filteredLevels);
    }

    let ratioOf = context._ratioOf || new Map();
    for (let i = 0; i < ratios.length && i < ids.length; i++)
        ratioOf.set(ids[i], ratios[i].ratio);

    context._ratioOf = ratioOf;
    context._shown = idsOf(filteredLevels);

    return ratioOf;
};

module.exports = events;
